package co.wtf.openspaces.mcp

import co.wtf.openspaces.{LiveDiagnostics, Person, RoomSlot, ScheduleSnapshot, StaticFileRoutes}
import co.wtf.openspaces.activities.ActivityService
import co.wtf.openspaces.auth.AuthenticatedTicketService
import co.wtf.openspaces.discussions.DiscussionStore
import co.wtf.openspaces.lightning_talks.LightningTalkService
import com.jamesward.ziohttp.mcp.*
import neotype.unwrap
import zio.*
import zio.json.*
import zio.schema.{Schema, derived}

import java.time.format.DateTimeFormatter

/** The schedule as an MCP Apps view (SEP-1865), for hosts that render views (Claude, ChatGPT).
  *
  * - `show_schedule` is the tool the model calls. Its text result is a compact Markdown schedule
  *   with a link to the web app: what the model reads, and all a host that doesn't render views shows.
  * - `ui://openspaces/schedule` is the view: a small HTML page that loads the web app's own
  *   `styles.css` and `agentview.js` from `baseUrl`, so it renders with the same components.
  * - `schedule_state` is app-only (hidden from the model): the view calls it through the host for
  *   the full [[ScheduleSnapshot]], encoded with the WebSocket's codecs.
  *
  * @param baseUrl the web app's public URL (`APP_BASE_URL`), without a trailing `/`
  */
final class ScheduleApp(baseUrl: String):
  import ScheduleApp.*

  private val base = baseUrl.stripSuffix("/")
  /** The app's WebSocket origin: the view follows live updates on the same socket as the web app. */
  private val socketOrigin = base.replaceFirst("^https://", "wss://").replaceFirst("^http://", "ws://")

  val resourceMeta: McpAppsResourceMeta =
    McpAppsResourceMeta(
      csp = Some(
        McpAppsCsp(
          // Scripts, styles and images from the app; GitHub avatars (github.com redirects to avatars).
          resourceDomains = Chunk(base, "https://github.com", "https://avatars.githubusercontent.com"),
          baseUriDomains = Chunk(base),
          connectDomains = Chunk(socketOrigin),
        ),
      ),
      prefersBorder = Some(true),
    )

  /** A view page: the app's stylesheet and script, resolved against the app's URL. The one
    * `agentview.js` bundle renders the view named by `<body data-view>`.
    */
  private def page(title: String, viewName: String): String =
    s"""<!doctype html>
       |<html lang="en">
       |<head>
       |<meta charset="utf-8">
       |<meta name="viewport" content="width=device-width, initial-scale=1">
       |<base href="$base/">
       |<title>$title</title>
       |<link rel="stylesheet" href="${StaticFileRoutes.versioned("styles.css")}">
       |<style>
       |  .AgentView-header { display: flex; justify-content: space-between; align-items: center; gap: 12px; padding: 12px 16px; }
       |  .AgentView-title { font-weight: 700; font-size: 1.1rem; }
       |  .AgentView-open { white-space: nowrap; }
       |  .AgentView-live { margin-left: 8px; font-size: 0.75rem; font-weight: 600; color: #16a34a; }
       |  .AgentView-offline { margin-left: 8px; font-size: 0.75rem; font-weight: 600; color: #b45309; }
       |  .AgentView-notice { margin: 0 16px 12px; padding: 8px 12px; border-radius: 8px; background: rgba(127, 127, 127, 0.15); }
       |  .AgentView-notice--error { background: rgba(220, 60, 60, 0.15); }
       |  .AgentView-stats { margin: 0 16px 12px; font-size: 0.75rem; opacity: 0.7; font-variant-numeric: tabular-nums; }
       |  .LatestUpdate-card { margin: 0 16px 16px; padding: 16px; border-radius: 12px; border: 2px solid rgba(127, 127, 127, 0.3); }
       |  .LatestUpdate-card--fresh { animation: latest-flash 1.2s ease-out; }
       |  @keyframes latest-flash { 0% { background: rgba(250, 204, 21, 0.55); border-color: #eab308; } 100% { background: transparent; } }
       |  .LatestUpdate-meta { display: flex; justify-content: space-between; font-size: 0.8rem; opacity: 0.75; font-variant-numeric: tabular-nums; }
       |  .LatestUpdate-seq { font-weight: 700; }
       |  .LatestUpdate-kind { display: inline-block; margin: 10px 0 6px; padding: 2px 10px; border-radius: 999px; font-size: 0.8rem; font-weight: 700; background: #2563eb; color: #fff; }
       |  .LatestUpdate-topic { font-size: 1.15rem; font-weight: 700; margin-bottom: 12px; overflow-wrap: anywhere; }
       |  .LatestUpdate-diff { display: grid; grid-template-columns: 1fr auto 1fr; gap: 8px; align-items: center; }
       |  .LatestUpdate-value { padding: 8px 10px; border-radius: 8px; font-size: 0.9rem; overflow-wrap: anywhere; }
       |  .LatestUpdate-value--before { background: rgba(220, 60, 60, 0.12); text-decoration: line-through; }
       |  .LatestUpdate-value--after { background: rgba(22, 163, 74, 0.15); font-weight: 600; }
       |  .LatestUpdate-label { font-size: 0.7rem; text-transform: uppercase; opacity: 0.6; margin-bottom: 2px; }
       |</style>
       |</head>
       |<body data-view="$viewName">
       |<div id="app"></div>
       |<script src="${StaticFileRoutes.versioned("agentview.js")}"></script>
       |</body>
       |</html>
       |""".stripMargin

  val html: String = page("OpenSpaces schedule", "schedule")

  val latestHtml: String = page("OpenSpaces latest change", "latest")

  val view: McpResourceHandler =
    McpApps.resourceHandler(viewUri, "openspaces-schedule", resourceMeta, Some("The OpenSpaces schedule, as the web app shows it"))(
      ZIO.succeed(html),
    )

  val latestView: McpResourceHandler =
    McpApps.resourceHandler(latestUri, "openspaces-latest-update", resourceMeta, Some("The most recent schedule change, live"))(
      ZIO.succeed(latestHtml),
    )

  val showLatestUpdate =
    McpApps.tool(
      McpTool("show_latest_update")
        .description(
          "Show only the most recent schedule change, live: sequence number, time, topic, kind of change, and the " +
            "value before and after. It replaces itself with each new change as it happens, without more tool " +
            "calls. Meant for watching real-time updates (e.g. while chaos mode runs); check delivery with " +
            "get_view_diagnostics.",
        )
        .annotations(readOnly = OptBool.True, destructive = OptBool.False, openWorld = OptBool.False)
        .handle[Any, Nothing, CallToolResult]:
          ZIO.succeed(McpApps.result(
            McpAppsFallbackText.parse(
              "Showing the latest schedule change, live. It updates by itself as changes arrive over the app's " +
                s"WebSocket. Turn on chaos (set_chaos) to generate changes. Full schedule: $base/#schedule",
            ).fold(_ => throw IllegalStateException("empty text"), identity),
          )),
      McpAppsToolMeta.View(latestUri, globalEntryPoint = true),
    )

  val showSchedule =
    McpApps.tool(
      McpTool("show_schedule")
        .description(
          "Show the event schedule: every day's time slots, rooms and scheduled topics, activities and " +
            "lightning talks. Hosts that render MCP Apps show it as the app's own schedule view, live: it " +
            "updates in real time as the schedule changes (votes, moves, chaos mode). Use this whenever the " +
            "user wants to see, watch or follow the schedule or its changes.",
        )
        .annotations(readOnly = OptBool.True, destructive = OptBool.False, openWorld = OptBool.False)
        .handle[DiscussionStore & ActivityService & LightningTalkService, Nothing, CallToolResult]:
          snapshot(None).map(s => McpApps.result(fallback(s, base))),
      McpAppsToolMeta.View(viewUri, globalEntryPoint = true),
    )

  val scheduleState =
    McpApps.tool(
      McpTool("schedule_state")
        .description("The schedule's full state, for the OpenSpaces schedule view.")
        .annotations(readOnly = OptBool.True, destructive = OptBool.False, openWorld = OptBool.False)
        .handle[DiscussionStore & ActivityService & LightningTalkService, Nothing, CallToolResult]:
          for
            you   <- OpenSpacesMcp.caller.get
            state <- snapshot(you)
          yield CallToolResult(
            content = Chunk(ToolContent.text("The OpenSpaces schedule, for its view.")),
            structuredContent = state.toJsonAST.toOption,
          ),
      McpAppsToolMeta.AppOnly,
    )

  /** App-only: a one-time WebSocket ticket for the signed-in caller, so the view can follow live
    * updates exactly as the web app does. The view only listens; it never sends actions. The ticket
    * is registered with [[LiveDiagnostics]] under a view id, so its socket can be told apart.
    */
  val liveTicket =
    McpApps.tool(
      McpTool("live_ticket")
        .description("A WebSocket ticket for an OpenSpaces view's live updates.")
        .annotations(readOnly = OptBool.True, destructive = OptBool.False, openWorld = OptBool.False)
        .handle[AuthenticatedTicketService, ToolError, LiveTicketRequest, CallToolResult]: request =>
          for
            you    <- OpenSpacesMcp.caller.get.someOrFail(ToolError("No signed-in user for this request."))
            host   <- OpenSpacesMcp.callerAgent.get
            ticket <- ZIO.serviceWithZIO[AuthenticatedTicketService](_.create(you))
            viewId <- LiveDiagnostics.global.viewTicketIssued(ticket, request.view.getOrElse("schedule"), you.unwrap, host.getOrElse("unknown"))
          yield CallToolResult(
            content = Chunk(ToolContent.text("A live-updates ticket for the view.")),
            structuredContent = Some(LiveTicket(ticket.uuid.toString, s"$socketOrigin/discussions", viewId).toJsonAST.toOption.get),
          ),
      McpAppsToolMeta.AppOnly,
    )

  /** App-only: the view's own account of its live updates, which the server checks against what
    * it sent. Called by the view through the host (standard `tools/call`) every few seconds.
    */
  val reportViewStatus =
    McpApps.tool(
      McpTool("report_view_status")
        .description("An OpenSpaces view reports its live-update status: received, applied and rendered messages.")
        .annotations(readOnly = OptBool.False, destructive = OptBool.False, idempotent = OptBool.True, openWorld = OptBool.False)
        .handle[Any, Nothing, LiveDiagnostics.ViewReport, CallToolResult]: report =>
          LiveDiagnostics.global.viewReported(report).map { serverSent =>
            CallToolResult(
              content = Chunk(ToolContent.text("Recorded.")),
              structuredContent = Some(ViewReportAck(serverSent.isDefined, serverSent).toJsonAST.toOption.get),
            )
          },
      McpAppsToolMeta.AppOnly,
    )

  /** For the model: are the caller's views getting live updates and rendering them? */
  val viewDiagnostics =
    McpTool("get_view_diagnostics")
      .description(
        "Check whether the user's OpenSpaces views (show_schedule, show_latest_update) are receiving live updates " +
          "and rendering them, independently of the view: for each view, what the server sent on its WebSocket " +
          "and what the view reports it received, applied and rendered, with delivery lag and a one-line " +
          "verdict (LIVE, CONNECTED idle, NOT CONNECTED, DISCONNECTED, BEHIND, ...), and whether chaos is on. " +
          "Hosts re-mount earlier views in a conversation, so several views may be listed. Also counts MCP events " +
          "emitted to agents, which are a separate channel. To test: set_chaos, open a view, wait ~20 s, call this.",
      )
      .annotations(readOnly = OptBool.True, destructive = OptBool.False, openWorld = OptBool.False)
      .handle[co.wtf.openspaces.ChaosControl, Nothing, LiveDiagnostics.Report]:
        for
          you   <- OpenSpacesMcp.caller.get
          chaos <- ZIO.serviceWithZIO[co.wtf.openspaces.ChaosControl](_.status)
          r     <- LiveDiagnostics.global.report(you.map(_.unwrap), Some(chaos))
        yield r

object ScheduleApp:
  /** What `live_ticket` returns: the ticket and the socket to present it on. */
  case class LiveTicket(ticket: String, url: String, viewId: String) derives JsonCodec

  case class LiveTicketRequest(
    @zio.schema.annotation.description("Which view asks: schedule or latest.") view: Option[String],
  ) derives Schema

  case class ViewReportAck(known: Boolean, serverSent: Option[Long]) derives JsonCodec

  val latestUri: McpUiUri =
    McpUiUri.parse("ui://openspaces/latest-update").fold(e => throw IllegalStateException(e.toString), identity)

  val viewUri: McpUiUri =
    McpUiUri.parse("ui://openspaces/schedule").fold(e => throw IllegalStateException(e.toString), identity)

  def snapshot(you: Option[Person]): URIO[DiscussionStore & ActivityService & LightningTalkService, ScheduleSnapshot] =
    for
      discussions <- ZIO.serviceWithZIO[DiscussionStore](_.snapshot)
      activities  <- ZIO.serviceWithZIO[ActivityService](_.snapshot)
      talks       <- ZIO.serviceWithZIO[LightningTalkService](_.snapshot)
    yield ScheduleSnapshot(you, discussions, activities, talks)

  private val dayFormat = DateTimeFormatter.ofPattern("EEEE MMM d")
  private val timeFormat = DateTimeFormatter.ofPattern("h:mm a")

  /** The schedule as compact Markdown: scheduled topics by day, time and room, then activities. */
  def fallback(s: ScheduleSnapshot, base: String): McpAppsFallbackText =
    val state = s.discussionState
    val days = s.slots.map { day =>
      val lines = day.slots.flatMap { forAllRooms =>
        forAllRooms.rooms.flatMap { room =>
          state.roomSlotContent(RoomSlot(room, forAllRooms.time)).map { d =>
            s"- ${forAllRooms.time.displayString} · ${room.name}: ${d.topic.unwrap} (${d.facilitatorDisplayName.getOrElse(d.facilitator.unwrap)})"
          }
        }
      }
      s"## ${day.date.format(dayFormat)}\n" + (if lines.isEmpty then "- Nothing scheduled yet" else lines.mkString("\n"))
    }
    val activities = s.activities.sortBy(_.eventTime.toString).map { a =>
      s"- ${a.eventTime.format(dayFormat)} ${a.eventTime.format(timeFormat)}: ${a.descriptionText} (${a.members.size} going)"
    }
    val unscheduled = s.discussions.count(_.roomSlot.isEmpty)
    val text =
      (List("# OpenSpaces schedule") ++ days ++
        Option.when(activities.nonEmpty)("## Activities\n" + activities.mkString("\n")).toList ++
        Option.when(unscheduled > 0)(s"$unscheduled proposed topics aren't scheduled yet.").toList ++
        List(s"Full schedule: $base/#schedule")).mkString("\n\n")
    McpAppsFallbackText.parse(text).fold(_ => throw IllegalStateException("empty schedule text"), identity)
