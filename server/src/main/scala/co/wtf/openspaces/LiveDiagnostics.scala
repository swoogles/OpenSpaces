package co.wtf.openspaces

import neotype.unwrap
import zio.*
import zio.http.WebSocketChannel
import zio.schema.*
import zio.schema.annotation.description

import java.time.Instant

/** What the server knows about live connections, so an agent (or a person reading `fly logs`) can
  * tell whether updates reach a view and get shown, without looking inside the host's iframe.
  *
  * Two sources, kept apart:
  *  - the server's own record of every WebSocket: opened, authenticated (web app, or which MCP Apps
  *    view), each message sent (numbered 1, 2, 3... per socket), closed and why;
  *  - what each MCP Apps view reports about itself through the app-only `report_view_status` tool
  *    (received, applied, rendered, errors), which the server can check against what it sent.
  *
  * Plus how many MCP events (`topic.schedule_changed`, ...) went out to agents, a separate channel.
  * Held in memory, like the sockets themselves; a deploy starts it empty. A single instance
  * ([[LiveDiagnostics.global]]), like a logger, because sockets, the session service and the MCP
  * tools all write to it.
  */
final class LiveDiagnostics private (state: Ref[LiveDiagnostics.State]):
  import LiveDiagnostics.*

  private def annotated(fields: (String, String)*)(effect: UIO[Unit]): UIO[Unit] =
    ZIO.logAnnotate(fields.map((k, v) => LogAnnotation(k, v)).toSet)(effect)

  /** `live_ticket`: a view is about to connect with this ticket. Returns the view's id. */
  def viewTicketIssued(ticket: Ticket, kind: String, owner: String, host: String): UIO[String] =
    for
      now <- Clock.instant
      id   = s"view-${ticket.uuid.toString.take(8)}"
      _   <- state.update { s =>
               val pruned = s.views.filter((_, v) => v.issuedAt.isAfter(now.minusSeconds(KeepSeconds)))
               s.copy(views = pruned + (id -> View(id, kind, owner, host, now)), byTicket = s.byTicket + (ticket -> id))
             }
      _   <- annotated("view_id" -> id, "view" -> kind, "user" -> owner, "host" -> host)(ZIO.logInfo("Live view: ticket issued"))
    yield id

  def socketOpened(channel: WebSocketChannel): UIO[Unit] =
    Clock.instant.flatMap(now => state.update(s => s.copy(sockets = s.sockets + (channel -> Socket(now, None, None, 0)))))

  /** A ticket was presented on `channel` and accepted. */
  def ticketRedeemed(ticket: Ticket, channel: WebSocketChannel, person: Person): UIO[Unit] =
    for
      now    <- Clock.instant
      viewId <- state.modify { s =>
                  val viewId = s.byTicket.get(ticket)
                  val socket = s.sockets.getOrElse(channel, Socket(now, None, None, 0)).copy(owner = Some(person.unwrap), viewId = viewId)
                  val views = viewId.fold(s.views)(id => s.views.updatedWith(id)(_.map(_.copy(connectedAt = Some(now)))))
                  (viewId, s.copy(views = views, byTicket = s.byTicket - ticket, byChannel = viewId.fold(s.byChannel)(id => s.byChannel + (channel -> id)), sockets = s.sockets + (channel -> socket)))
                }
      _      <- annotated("user" -> person.unwrap, "client" -> viewId.fold("web app")(id => s"MCP view $id"))(ZIO.logInfo("WebSocket authenticated"))
    yield ()

  def ticketRefused(channel: WebSocketChannel, reason: String): UIO[Unit] =
    annotated("stage" -> "redeem_ticket", "reason" -> reason)(ZIO.logWarning("WebSocket ticket refused"))

  /** One message went out on `channel`: numbered per socket, and timed for views. `change` is a
    * message that changes what a view shows (not a keep-alive, Slack counts or a state replacement).
    */
  def sent(channel: WebSocketChannel, change: Boolean): UIO[Unit] =
    Clock.instant.flatMap { now =>
      state.update { s =>
        s.sockets.get(channel).fold(s) { socket =>
          val views = socket.viewId.fold(s.views)(id => s.views.updatedWith(id)(_.map { v =>
            v.copy(
              sent = v.sent + 1,
              sentAt = (v.sentAt :+ now.toEpochMilli).takeRight(SentTimes),
              changesSent = v.changesSent + (if change then 1 else 0),
              lastChangeSentAt = if change then Some(now.toEpochMilli) else v.lastChangeSentAt,
            )
          }))
          s.copy(sockets = s.sockets + (channel -> socket.copy(sent = socket.sent + 1)), views = views)
        }
      }
    }

  def socketClosed(channel: WebSocketChannel, reason: String): UIO[Unit] =
    for
      now    <- Clock.instant
      closed <- state.modify { s =>
                  val socket = s.sockets.get(channel)
                  val views = socket.flatMap(_.viewId).fold(s.views)(id =>
                    s.views.updatedWith(id)(_.map(v => if v.closedAt.isDefined then v else v.copy(closedAt = Some(now), closeReason = Some(reason)))),
                  )
                  (socket, s.copy(sockets = s.sockets - channel, byChannel = s.byChannel - channel, views = views))
                }
      _      <- ZIO.foreachDiscard(closed) { socket =>
                  annotated(
                    "user" -> socket.owner.getOrElse("(not signed in)"),
                    "client" -> socket.viewId.fold("web app")(id => s"MCP view $id"),
                    "reason" -> reason,
                    "messages_sent" -> socket.sent.toString,
                    "open_seconds" -> (now.getEpochSecond - socket.openedAt.getEpochSecond).toString,
                  )(ZIO.logInfo("WebSocket closed"))
                }
    yield ()

  /** A view's own report. Returns how many messages the server has sent it, so the view can show both. */
  def viewReported(report: ViewReport): UIO[Option[Long]] =
    for
      now    <- Clock.instant
      result <- state.modify { s =>
                  s.views.get(report.viewId) match
                    case None => ((None, None), s)
                    case Some(v) =>
                      val updated = v.copy(report = Some(report), reportedAt = Some(now), reports = v.reports + 1)
                      ((Some(v), Some(updated)), s.copy(views = s.views + (v.id -> updated)))
                }
      _      <- result match
                  case (None, _) => annotated("view_id" -> report.viewId)(ZIO.logWarning("Live view: report from an unknown view (issued before a deploy?)"))
                  case (Some(before), Some(after)) =>
                    val changed = before.report.forall(r => r.state != report.state || r.error != report.error || r.decodeErrors != report.decodeErrors)
                    val periodic = before.reports % 15 == 0 // about every 30 s while a view reports every 2 s
                    ZIO.when(changed || periodic)(
                      annotated(
                        "view_id" -> after.id, "view" -> after.kind, "host" -> after.host, "state" -> report.state,
                        "server_sent" -> after.sent.toString, "view_received" -> report.received.toString,
                        "view_applied" -> report.applied.toString, "view_rendered" -> report.renders.toString,
                        "decode_errors" -> report.decodeErrors.toString,
                        "delivery_lag_ms" -> lagMs(after, now).fold("unknown")(_.toString),
                        "view_error" -> report.error.getOrElse(""),
                      )(if report.error.isDefined || report.decodeErrors > 0 then ZIO.logWarning("Live view status") else ZIO.logInfo("Live view status")),
                    ).unit
                  case _ => ZIO.unit
    yield result._2.map(_.sent)

  def mcpEventsEmitted(event: String, count: Int): UIO[Unit] =
    ZIO.when(count > 0)(
      Clock.instant.flatMap(now => state.update(s => s.copy(mcpEvents = s.mcpEvents.updated(event, (s.mcpEvents.get(event).fold(0L)(_._1) + count, now))))),
    ).unit

  def report(owner: Option[String], chaos: Option[ChaosControl.Status] = None): UIO[Report] =
    for
      now <- Clock.instant
      s   <- state.get
    yield
      val views = s.views.values.filter(v => owner.forall(_ == v.owner)).toList.sortBy(_.issuedAt).reverse.take(10)
      Report(
        views = views.map(v => describe(v, now, chaos)),
        webAppSockets = s.sockets.values.count(_.viewId.isEmpty),
        mcpEvents = s.mcpEvents.toList.sortBy(_._1).map { case (event, (n, at)) => McpEventCount(event, n, now.getEpochSecond - at.getEpochSecond) },
        chaos = chaos.fold("unknown")(chaosText),
      )

object LiveDiagnostics:
  private val KeepSeconds = 2 * 3600L
  private val SentTimes = 500

  /** What a view says about itself (`report_view_status`). Counts are since the view's socket opened. */
  case class ViewReport(
    @description("The viewId live_ticket returned.") viewId: String,
    @description("connecting, live, reconnecting or error.") state: String,
    @description("Messages received on the WebSocket since it opened.") received: Long,
    @description("Messages decoded and applied to the view's state.") applied: Long,
    @description("Messages the view couldn't decode.") decodeErrors: Long,
    @description("DOM updates observed after applying messages.") renders: Long,
    @description("Messages that changed what the view shows (keep-alives and state replacements don't).") changes: Option[Long],
    @description("Milliseconds since the last message arrived, on the view's clock.") lastReceivedAgoMs: Option[Long],
    @description("Milliseconds since the DOM last changed, on the view's clock.") lastRenderAgoMs: Option[Long],
    @description("The latest change, as shown.") lastChange: Option[String],
    @description("The latest connection error, if any.") error: Option[String],
  ) derives Schema

  final case class View(
    id: String,
    kind: String,
    owner: String,
    host: String,
    issuedAt: Instant,
    connectedAt: Option[Instant] = None,
    closedAt: Option[Instant] = None,
    closeReason: Option[String] = None,
    sent: Long = 0,
    sentAt: Vector[Long] = Vector.empty,
    changesSent: Long = 0,
    lastChangeSentAt: Option[Long] = None,
    report: Option[ViewReport] = None,
    reportedAt: Option[Instant] = None,
    reports: Long = 0,
  )

  final case class Socket(openedAt: Instant, owner: Option[String], viewId: Option[String], sent: Long)

  final case class State(
    views: Map[String, View] = Map.empty,
    byTicket: Map[Ticket, String] = Map.empty,
    byChannel: Map[WebSocketChannel, String] = Map.empty,
    sockets: Map[WebSocketChannel, Socket] = Map.empty,
    mcpEvents: Map[String, (Long, Instant)] = Map.empty,
  )

  final case class ViewStatus(
    viewId: String,
    view: String,
    host: String,
    issuedSecondsAgo: Long,
    socket: String,
    @description("All messages the server sent this view's socket, keep-alives and initial state included.") serverSent: Long,
    @description("Of those, schedule changes: what the view should visibly update for.") serverChangesSent: Long,
    serverLastChangeSecondsAgo: Option[Long],
    viewReceived: Option[Long],
    viewApplied: Option[Long],
    viewChanges: Option[Long],
    viewRendered: Option[Long],
    decodeErrors: Option[Long],
    deliveryLagMs: Option[Long],
    lastReportSecondsAgo: Option[Long],
    lastRenderSecondsAgo: Option[Long],
    lastChange: Option[String],
    viewError: Option[String],
    verdict: String,
  ) derives Schema

  final case class McpEventCount(event: String, emitted: Long, lastSecondsAgo: Long) derives Schema

  final case class Report(
    @description("The caller's MCP Apps views, newest first: what the server sent each, and what each says it received and rendered.")
    views: List[ViewStatus],
    @description("Open WebSocket connections from the web app (not views).")
    webAppSockets: Int,
    @description("MCP events emitted to agents (topic.schedule_changed, ...): a separate channel from the views' WebSocket updates.")
    mcpEvents: List[McpEventCount],
    @description("Chaos modes right now. They reset to off on every deploy.")
    chaos: String,
  ) derives Schema

  def chaosText(c: ChaosControl.Status): String =
    s"schedule ${if c.schedule then "on" else "off"}, full ${if c.full then "on" else "off"}, hackathon ${if c.hackathon then "on" else "off"}"

  /** Server send time of the view's last received message, against when the view says it got it. */
  private[openspaces] def lagMs(v: View, now: Instant): Option[Long] =
    for
      r      <- v.report
      ago    <- r.lastReceivedAgoMs
      at     <- v.reportedAt
      offset  = v.sent - v.sentAt.size // index (1-based) of sentAt(0) is offset + 1
      i       = (r.received - offset - 1).toInt
      sentMs <- v.sentAt.lift(i)
    yield math.max(0L, at.toEpochMilli - ago - sentMs)

  private[openspaces] def describe(v: View, now: Instant, chaos: Option[ChaosControl.Status] = None): ViewStatus =
    val secs = (i: Instant) => now.getEpochSecond - i.getEpochSecond
    val r = v.report
    val socket = (v.connectedAt, v.closedAt) match
      case (None, _)          => "never connected"
      case (Some(_), Some(_)) => s"closed: ${v.closeReason.getOrElse("unknown")}"
      case (Some(_), None)    => "open"
    ViewStatus(
      viewId = v.id,
      view = v.kind,
      host = v.host,
      issuedSecondsAgo = secs(v.issuedAt),
      socket = socket,
      serverSent = v.sent,
      serverChangesSent = v.changesSent,
      serverLastChangeSecondsAgo = v.lastChangeSentAt.map(ms => (now.toEpochMilli - ms) / 1000),
      viewReceived = r.map(_.received),
      viewApplied = r.map(_.applied),
      viewChanges = r.flatMap(_.changes),
      viewRendered = r.map(_.renders),
      decodeErrors = r.map(_.decodeErrors),
      deliveryLagMs = lagMs(v, now),
      lastReportSecondsAgo = v.reportedAt.map(secs),
      lastRenderSecondsAgo = for { at <- v.reportedAt; ago <- r.flatMap(_.lastRenderAgoMs) } yield secs(at) + ago / 1000,
      lastChange = r.flatMap(_.lastChange),
      viewError = r.flatMap(_.error),
      verdict = verdict(v, now, chaos),
    )

  /** One line an agent can act on. "LIVE" only when the server sent schedule changes recently
    * AND the view says it rendered after them. Keep-alives and state replacements are not changes.
    */
  private[openspaces] def verdict(v: View, now: Instant, chaos: Option[ChaosControl.Status] = None): String =
    val reportAge = v.reportedAt.map(at => now.getEpochSecond - at.getEpochSecond)
    val changeAge = v.lastChangeSentAt.map(ms => (now.toEpochMilli - ms) / 1000)
    val idleHint = chaos match
      case Some(c) if !(c.schedule || c.full || c.hackathon) => " Chaos is off (it resets on every deploy): turn it on with set_chaos to test."
      case Some(c) => s" Chaos is on (${chaosText(c)}), but it made no change: are there topics to move?"
      case None => " Turn on chaos (set_chaos) to test live updates."
    (v.connectedAt, v.closedAt, v.report) match
      case (None, _, Some(r)) if r.error.isDefined => s"NOT CONNECTED: the view couldn't open the WebSocket (${r.error.get})."
      case (None, _, _) if now.getEpochSecond - v.issuedAt.getEpochSecond > 15 =>
        "NOT CONNECTED: the view got a ticket but never opened the WebSocket. Blocked by the host (CSP connect-src) or the network?"
      case (None, _, _)                    => "CONNECTING: ticket issued moments ago."
      case (Some(_), Some(_), _)           => s"DISCONNECTED: ${v.closeReason.getOrElse("socket closed")}. A view still on screen reconnects with a new ticket; hosts also drop views they unmount."
      case (Some(_), None, None)           => "CONNECTED, but the view hasn't reported yet: it may not be running (no report_view_status calls)."
      case (Some(_), None, Some(_)) if reportAge.exists(_ > 20) =>
        s"CONNECTED, but the view's last report was ${reportAge.get} s ago: it may be off screen or closed by the host."
      case (Some(_), None, Some(r)) if r.received < v.sent - 2 =>
        s"BEHIND: server sent ${v.sent} messages, the view has received ${r.received}."
      case (Some(_), None, Some(r)) if r.decodeErrors > 0 =>
        s"DEGRADED: the view couldn't decode ${r.decodeErrors} of ${r.received} messages."
      case (Some(_), None, Some(r)) if !changeAge.exists(_ <= 30) =>
        s"CONNECTED, idle: no schedule changes sent in the last ${changeAge.fold("while (none since it connected)")(a => s"$a s")}; " +
          s"the ${r.received} messages it received were initial state and keep-alives, which don't re-render.$idleHint"
      case (Some(_), None, Some(r)) if r.renders > 0 && r.lastRenderAgoMs.exists(_ <= 30000) =>
        s"LIVE: server sent ${v.changesSent} changes, the view applied ${r.changes.fold(r.applied)(identity)} and re-rendered ${r.renders} times, last ${r.lastRenderAgoMs.get / 1000} s before its last report."
      case (Some(_), None, Some(r)) =>
        s"RECEIVING, NOT RENDERING: server sent ${v.changesSent} changes (last ${changeAge.get} s ago) and the view received them, but its DOM hasn't changed in 30 s."

  val global: LiveDiagnostics =
    Unsafe.unsafe(implicit unsafe => LiveDiagnostics(Ref.unsafe.make(State())))
