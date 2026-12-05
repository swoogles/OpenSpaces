package co.wtf.openspaces.mcp

import co.wtf.openspaces.{Person, RoomSlot, ScheduleSnapshot}
import co.wtf.openspaces.activities.ActivityService
import co.wtf.openspaces.auth.AuthenticatedTicketService
import co.wtf.openspaces.discussions.DiscussionStore
import co.wtf.openspaces.lightning_talks.LightningTalkService
import com.jamesward.ziohttp.mcp.*
import neotype.unwrap
import zio.*
import zio.json.*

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

  /** The view: the app's stylesheet and script, resolved against the app's URL. */
  val html: String =
    s"""<!doctype html>
       |<html lang="en">
       |<head>
       |<meta charset="utf-8">
       |<meta name="viewport" content="width=device-width, initial-scale=1">
       |<base href="$base/">
       |<title>OpenSpaces schedule</title>
       |<link rel="stylesheet" href="styles.css">
       |<style>
       |  .AgentView-header { display: flex; justify-content: space-between; align-items: center; gap: 12px; padding: 12px 16px; }
       |  .AgentView-title { font-weight: 700; font-size: 1.1rem; }
       |  .AgentView-open { white-space: nowrap; }
       |  .AgentView-live { margin-left: 8px; font-size: 0.75rem; font-weight: 600; color: #16a34a; }
       |  .AgentView-notice { margin: 0 16px 12px; padding: 8px 12px; border-radius: 8px; background: rgba(127, 127, 127, 0.15); }
       |  .AgentView-notice--error { background: rgba(220, 60, 60, 0.15); }
       |</style>
       |</head>
       |<body>
       |<div id="app"></div>
       |<script src="agentview.js"></script>
       |</body>
       |</html>
       |""".stripMargin

  val view: McpResourceHandler =
    McpApps.resourceHandler(viewUri, "openspaces-schedule", resourceMeta, Some("The OpenSpaces schedule, as the web app shows it"))(
      ZIO.succeed(html),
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
    * updates exactly as the web app does. The view only listens; it never sends actions.
    */
  val liveTicket =
    McpApps.tool(
      McpTool("live_ticket")
        .description("A WebSocket ticket for the OpenSpaces schedule view's live updates.")
        .annotations(readOnly = OptBool.True, destructive = OptBool.False, openWorld = OptBool.False)
        .handle[AuthenticatedTicketService, ToolError, CallToolResult]:
          for
            you    <- OpenSpacesMcp.caller.get.someOrFail(ToolError("No signed-in user for this request."))
            ticket <- ZIO.serviceWithZIO[AuthenticatedTicketService](_.create(you))
          yield CallToolResult(
            content = Chunk(ToolContent.text("A live-updates ticket for the schedule view.")),
            structuredContent = Some(LiveTicket(ticket.uuid.toString, s"$socketOrigin/discussions").toJsonAST.toOption.get),
          ),
      McpAppsToolMeta.AppOnly,
    )

object ScheduleApp:
  /** What `live_ticket` returns: the ticket and the socket to present it on. */
  case class LiveTicket(ticket: String, url: String) derives JsonCodec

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
