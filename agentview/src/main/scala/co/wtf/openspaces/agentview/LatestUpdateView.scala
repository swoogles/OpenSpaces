package co.wtf.openspaces.agentview

import co.wtf.openspaces.WebSocketMessageFromServer
import co.wtf.openspaces.WebSocketMessageFromServer.{ActivityActionConfirmedMessage, DiscussionActionConfirmedMessage, HackathonProjectActionConfirmedMessage, LightningTalkActionConfirmedMessage}
import co.wtf.openspaces.discussions.{DiscussionActionConfirmed, DiscussionState, ScheduleChange}
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.ast.Json

import scala.scalajs.js

/** The most recent schedule change, live: a minimal view for testing real-time updates in a host.
  *
  * It needs no `schedule_state` call: the socket's first messages replace the whole state, and each
  * later discussion event is described against the state before it ([[ScheduleChange]]). Each new
  * change replaces the card, which flashes, so a change is obvious at a glance.
  */
object LatestUpdateView:

  /** A change as shown: the socket's message number, when it arrived, and what changed. */
  final case class Shown(seq: Long, receivedAt: Double, change: ScheduleChange)

  def main(bridge: HostBridge, appUrl: String): Unit =
    var discussions = DiscussionState.empty
    val latest = Var(Option.empty[Shown])

    def other(seq: Long, kind: String): Boolean =
      latest.set(Some(Shown(seq, js.Date.now(), ScheduleChange(kind, "(not a discussion topic)", "—", "—"))))
      true

    val onMessage: (Long, WebSocketMessageFromServer) => Boolean = {
      case (_, DiscussionActionConfirmedMessage(replace: DiscussionActionConfirmed.StateReplace)) =>
        discussions = discussions(replace)
        false
      case (seq, DiscussionActionConfirmedMessage(event)) =>
        val change = ScheduleChange.describe(discussions, event)
        discussions = discussions(event)
        change.foreach(c => latest.set(Some(Shown(seq, js.Date.now(), c))))
        change.isDefined
      case (seq, ActivityActionConfirmedMessage(event)) if !event.toString.startsWith("StateReplace") =>
        other(seq, s"Activity: ${event.productPrefix}")
      case (seq, LightningTalkActionConfirmedMessage(event)) if !event.toString.startsWith("StateReplace") =>
        other(seq, s"Lightning talk: ${event.productPrefix}")
      case (seq, HackathonProjectActionConfirmedMessage(event)) if !event.toString.startsWith("StateReplace") =>
        other(seq, s"Hackathon: ${event.productPrefix}")
      case _ => false // state replacements, keep-alives, Slack counts, locations
    }

    val link = LiveLink(bridge, "latest", onMessage)
    latest.signal.changes.foreach(_.foreach(s => link.setLastChange(describe(s))))(unsafeWindowOwner)

    val app =
      div(
        cls := "AgentView LatestUpdate",
        div(
          cls := "AgentView-header",
          div(
            cls := "AgentView-title",
            "Latest schedule change",
            child <-- link.state.signal.map {
              case LiveLink.State.Live            => span(cls := "AgentView-live", "● Live")
              case LiveLink.State.Connecting      => span(cls := "AgentView-offline", "Connecting…")
              case LiveLink.State.Reconnecting(_) => span(cls := "AgentView-offline", "Reconnecting…")
            },
          ),
          a(
            cls := "AgentView-open",
            href := appUrl,
            "Open the app",
            onClick.preventDefault --> (_ => bridge.request("ui/open-link", Json.Obj("url" -> Json.Str(appUrl)))),
          ),
        ),
        child.maybe <-- link.state.signal.map {
          case LiveLink.State.Reconnecting(reason) => Some(div(cls := "AgentView-notice AgentView-notice--error", s"Live updates interrupted: $reason"))
          case _                                    => None
        },
        child <-- latest.signal.map {
          case None        => div(cls := "AgentView-notice", "Waiting for the next change… (turn on chaos mode to make some)")
          case Some(shown) => card(shown)
        },
        div(cls := "AgentView-stats", child.text <-- link.stats.signal.map(LiveLink.statsLine)),
      )

    renderOnDomContentLoaded(dom.document.getElementById("app"), app)
    AgentView.handshake(bridge).foreach(_ => link.start(dom.document.getElementById("app")))(scala.concurrent.ExecutionContext.global)

  private def time(at: Double): String = new js.Date(at).toLocaleTimeString()

  def describe(s: Shown): String =
    s"#${s.seq} at ${time(s.receivedAt)}: ${s.change.kind} \"${s.change.topic}\" (${s.change.previous} → ${s.change.next})"

  /** A new element per change, so the flash animation runs each time. */
  private def card(shown: Shown): HtmlElement =
    div(
      cls := "LatestUpdate-card LatestUpdate-card--fresh",
      dataAttr("seq") := shown.seq.toString,
      div(
        cls := "LatestUpdate-meta",
        span(cls := "LatestUpdate-seq", s"#${shown.seq}"),
        span(cls := "LatestUpdate-time", time(shown.receivedAt)),
      ),
      span(cls := "LatestUpdate-kind", shown.change.kind),
      div(cls := "LatestUpdate-topic", shown.change.topic),
      div(
        cls := "LatestUpdate-diff",
        div(div(cls := "LatestUpdate-label", "Before"), div(cls := "LatestUpdate-value LatestUpdate-value--before", shown.change.previous)),
        span("→"),
        div(div(cls := "LatestUpdate-label", "After"), div(cls := "LatestUpdate-value LatestUpdate-value--after", shown.change.next)),
      ),
    )
