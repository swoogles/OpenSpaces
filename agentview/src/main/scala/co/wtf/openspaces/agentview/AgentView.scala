package co.wtf.openspaces.agentview

import co.wtf.openspaces.{ConnectionStatusUI, Person, RoomSlot, ScheduleSnapshot, WebSocketMessageFromServer}
import co.wtf.openspaces.WebSocketMessageFromServer.{ActivityActionConfirmedMessage, DiscussionActionConfirmedMessage, LightningTalkActionConfirmedMessage}
import co.wtf.openspaces.activities.ActivityState
import co.wtf.openspaces.components.LinearScheduleView
import co.wtf.openspaces.discussions.DiscussionState
import co.wtf.openspaces.lighting_talks.LightningTalkState
import com.raquo.laminar.api.L.{*, given}
import neotype.unwrap
import org.scalajs.dom
import zio.json.*
import zio.json.ast.Json

import scala.concurrent.ExecutionContext.Implicits.global
import scala.util.{Failure, Success}

/** The OpenSpaces schedule as an MCP Apps view.
  *
  * It renders the web app's own `LinearScheduleView` (same components, same `styles.css`) from a
  * [[ScheduleSnapshot]] that it asks the host for through the app-only `schedule_state` tool.
  * Nothing here votes or edits: the view is read-only, and points to the web app for that.
  */
object AgentView:

  private enum Status:
    case Connecting
    case Ready
    case Failed(message: String)

  /** The schedule's components expect a live connection; the view has none, so every action is
    * refused, and the refusal is shown as a hint to open the web app.
    */
  private object ReadOnly extends ConnectionStatusUI:
    private val error = Var(Option.empty[String])
    val userErrorSignal: Signal[Option[String]] = error.signal
    def reportError(message: String): Unit = error.set(Some("This view is read-only: open OpenSpaces to vote or edit."))
    def clearError(): Unit = error.set(None)
    def checkReady(): Boolean = false

  /** One bundle, two views: the page's `<body data-view>` picks which. */
  def main(args: Array[String]): Unit =
    val bridge = HostBridge(dom.window.parent)
    val appUrl = dom.document.baseURI
    Option(dom.document.body.getAttribute("data-view")) match
      case Some("latest") => LatestUpdateView.main(bridge, appUrl)
      case _              => schedule(bridge, appUrl)

  /** The MCP Apps handshake, then size reports (only after it, as the spec requires). */
  def handshake(bridge: HostBridge): scala.concurrent.Future[Unit] =
    bridge
      .request(
        "ui/initialize",
        Json.Obj(
          "appCapabilities" -> Json.Obj("availableDisplayModes" -> Json.Arr(Json.Str("inline"), Json.Str("fullscreen"))),
          "appInfo"         -> Json.Obj("name" -> Json.Str("openspaces-schedule"), "version" -> Json.Str("1.0.0")),
          "protocolVersion" -> Json.Str("2026-01-26"),
        ),
      )
      .map { _ =>
        bridge.notify("ui/notifications/initialized", Json.Obj())
        reportSize(bridge)
      }

  private def schedule(bridge: HostBridge, appUrl: String): Unit =
    val snapshot = Var(Option.empty[ScheduleSnapshot])
    val status = Var[Status](Status.Connecting)

    val viewer = Var(Person(""))
    // Seeded from the snapshot, then kept current by the live updates the web app also gets.
    val discussions = Var(DiscussionState.empty)
    val activities = Var(ActivityState.empty)
    val lightningTalks = Var(LightningTalkState.empty)
    val apply: (Long, WebSocketMessageFromServer) => Boolean = {
      case (_, DiscussionActionConfirmedMessage(event))    => discussions.update(_(event)); true
      case (_, ActivityActionConfirmedMessage(event))      => activities.update(_(event)); true
      case (_, LightningTalkActionConfirmedMessage(event)) => lightningTalks.update(_(event)); true
      case _                                               => false // votes' Slack counts, locations, auth: not shown here
    }
    val link = LiveLink(bridge, "schedule", apply)

    val app =
      div(
        cls := "AgentView",
        div(
          cls := "AgentView-header",
          div(
            cls := "AgentView-title",
            "OpenSpaces schedule",
            child.maybe <-- link.state.signal.map {
              case LiveLink.State.Live            => Some(span(cls := "AgentView-live", "● Live"))
              case LiveLink.State.Reconnecting(_) => Some(span(cls := "AgentView-offline", "Reconnecting…"))
              case LiveLink.State.Connecting      => None
            },
          ),
          a(
            cls := "AgentView-open",
            href := appUrl,
            "Open the app",
            // A sandboxed view can't navigate: ask the host to open the link.
            onClick.preventDefault --> (_ => bridge.request("ui/open-link", Json.Obj("url" -> Json.Str(appUrl)))),
          ),
        ),
        child.maybe <-- ReadOnly.userErrorSignal.map(_.map(message => div(cls := "AgentView-notice", message))),
        child <-- status.signal.map {
          case Status.Connecting      => div(cls := "AgentView-notice", "Loading the schedule…")
          case Status.Failed(message) => div(cls := "AgentView-notice AgentView-notice--error", s"Couldn't load the schedule: $message")
          case Status.Ready           => emptyNode
        },
        LinearScheduleView(
          $discussionState = discussions.signal,
          $lightningTalkState = lightningTalks.signal,
          $activityState = activities.signal,
          topicUpdates = _ => ReadOnly.reportError(""),
          sendActivityAction = _ => ReadOnly.reportError(""),
          name = viewer.signal,
          isAdmin = Signal.fromValue(false),
          setErrorMsg = Observer.empty,
          connectionStatus = ReadOnly,
          unscheduledMenuState = Var(Option.empty[RoomSlot]),
        ),
        div(cls := "AgentView-stats", child.text <-- link.stats.signal.map(LiveLink.statsLine)),
      )

    renderOnDomContentLoaded(dom.document.getElementById("app"), app)

    val loaded =
      for
        _      <- handshake(bridge)
        result <- bridge.request("tools/call", Json.Obj("name" -> Json.Str("schedule_state"), "arguments" -> Json.Obj()))
      yield decode(result)

    loaded.onComplete {
      case Success(Right(value)) =>
        value.you.foreach(viewer.set)
        snapshot.set(Some(value))
        discussions.set(value.discussionState)
        activities.set(value.activityState)
        lightningTalks.set(value.lightningTalkState)
        status.set(Status.Ready)
        link.start(dom.document.getElementById("app"))
      case Success(Left(message)) => status.set(Status.Failed(message))
      case Failure(error)         => status.set(Status.Failed(error.getMessage))
    }

  /** A `tools/call` result's `structuredContent`, as the shared snapshot type. */
  private def decode(result: Json): Either[String, ScheduleSnapshot] =
    result.asObject.flatMap(_.get("structuredContent")) match
      case None          => Left("the schedule_state result had no structured content")
      case Some(content) => content.as[ScheduleSnapshot]

  /** Hosts size a flexible view from these notifications (spec: Container Dimensions). The body
    * is observed because its height follows the content; the root element's follows the frame.
    */
  private def reportSize(bridge: HostBridge): Unit =
    var last = (0, 0)
    val observer = new dom.ResizeObserver((_, _) =>
      val element = dom.document.documentElement
      val size = (element.scrollWidth, element.scrollHeight)
      if size != last then
        last = size
        bridge.notify("ui/notifications/size-changed", Json.Obj("width" -> Json.Num(size._1), "height" -> Json.Num(size._2)))
    )
    observer.observe(dom.document.body)
