package co.wtf.openspaces.agentview

import co.wtf.openspaces.{Ticket, WebSocketMessageFromClient, WebSocketMessageFromServer}
import com.raquo.laminar.api.L.{*, given}
import org.scalajs.dom
import zio.json.*
import zio.json.ast.Json

import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js
import scala.util.{Failure, Success}

/** A view's live connection to the app's WebSocket, and its own account of it.
  *
  * It follows the socket with tickets from `live_ticket` (reconnecting with backoff), numbers the
  * messages it receives (1, 2, 3... as the server numbers what it sends), counts which it applied,
  * and counts renders: DOM changes under `#app` that follow an applied message. Every 2 seconds,
  * when anything changed (and every 10 seconds regardless), it reports through the host:
  *  - `report_view_status`, an app-only tool, so the server can check the view against what it sent;
  *  - `ui/update-model-context`, so the model sees the view's state on its next turn (MCP Apps native).
  */
final class LiveLink(bridge: HostBridge, viewKind: String, onMessage: (Long, WebSocketMessageFromServer) => Boolean):
  import LiveLink.*

  val state: Var[State] = Var(State.Connecting)
  val stats: Var[Stats] = Var(Stats())

  private var viewId = Option.empty[String]
  private var lastReceivedAt = Option.empty[Double]
  private var lastRenderAt = Option.empty[Double]
  private var renderPending = false
  private var lastChange = Option.empty[String]
  private var lastError = Option.empty[String]
  private var lastReported = ""
  private var lastReportAt = 0.0
  private var lastContext = ""

  /** Start following, observing renders under `root`. */
  def start(root: dom.Element): Unit =
    new dom.MutationObserver((_, _) =>
      if renderPending then
        renderPending = false
        lastRenderAt = Some(js.Date.now())
        stats.update(s => s.copy(renders = s.renders + 1))
    ).observe(root, new dom.MutationObserverInit { childList = true; subtree = true; characterData = true; attributes = true })
    follow(attempt = 0)
    dom.window.setInterval(() => report(), 2000)

  /** What the view shows as the latest change, for reports and the model's context. */
  def setLastChange(text: String): Unit = lastChange = Some(text)

  private def follow(attempt: Int): Unit =
    def retry(reason: String): Unit =
      lastError = Some(reason)
      state.set(State.Reconnecting(reason))
      val delay = math.min(30000, 2000 * (1 << math.min(attempt, 4)))
      dom.window.setTimeout(() => follow(attempt + 1), delay)
      report(force = true)
    bridge
      .request("tools/call", Json.Obj("name" -> Json.Str("live_ticket"), "arguments" -> Json.Obj("view" -> Json.Str(viewKind))))
      .map(_.asObject.flatMap(_.get("structuredContent")).flatMap(_.as[LiveTicket].toOption))
      .onComplete {
        case Success(Some(ticket)) =>
          viewId = Some(ticket.viewId)
          // Counts are per socket, like the server's.
          stats.set(Stats())
          val socket = new dom.WebSocket(ticket.url)
          var opened = false
          socket.onopen = _ =>
            opened = true
            val hello: WebSocketMessageFromClient = WebSocketMessageFromClient.TicketMessage(Ticket(java.util.UUID.fromString(ticket.ticket)))
            socket.send(hello.toJson)
            lastError = None
            state.set(State.Live)
            report(force = true)
          socket.onmessage = event =>
            lastReceivedAt = Some(js.Date.now())
            val index = stats.now().received + 1
            stats.update(s => s.copy(received = index))
            event.data.toString.fromJson[WebSocketMessageFromServer] match
              case Right(message) =>
                stats.update(s => s.copy(applied = s.applied + 1))
                if onMessage(index, message) then
                  renderPending = true
                  stats.update(s => s.copy(changes = s.changes + 1))
              case Left(error) =>
                lastError = Some(s"couldn't decode message $index: ${error.take(120)}")
                stats.update(s => s.copy(decodeErrors = s.decodeErrors + 1))
          socket.onerror = _ => lastError = Some(if opened then "WebSocket error" else s"WebSocket to ${ticket.url} failed to open (blocked by the host's CSP or the network?)")
          socket.onclose = event => retry(s"socket closed (code ${event.code}${Option(event.reason).filter(_.nonEmpty).fold("")(r => s": $r")})${lastError.fold("")(e => s"; $e")}")
        case Success(None)  => retry("live_ticket returned no ticket")
        case Failure(error) => retry(s"live_ticket failed: ${error.getMessage}")
      }

  private def report(force: Boolean = false): Unit =
    viewId.foreach { id =>
      val s = stats.now()
      val now = js.Date.now()
      val stateName = state.now() match
        case State.Connecting      => "connecting"
        case State.Live            => "live"
        case State.Reconnecting(_) => "reconnecting"
      val fingerprint = s"$stateName/${s.received}/${s.applied}/${s.renders}/${s.decodeErrors}/$lastError"
      if force || fingerprint != lastReported || now - lastReportAt > 10000 then
        lastReported = fingerprint
        lastReportAt = now
        val fields = List(
          "viewId" -> Json.Str(id),
          "state" -> Json.Str(stateName),
          "received" -> Json.Num(s.received),
          "applied" -> Json.Num(s.applied),
          "decodeErrors" -> Json.Num(s.decodeErrors),
          "renders" -> Json.Num(s.renders),
          "changes" -> Json.Num(s.changes),
        ) ++ lastReceivedAt.map(at => "lastReceivedAgoMs" -> Json.Num((now - at).toLong)) ++
          lastRenderAt.map(at => "lastRenderAgoMs" -> Json.Num((now - at).toLong)) ++
          lastChange.map(c => "lastChange" -> Json.Str(c)) ++
          lastError.map(e => "error" -> Json.Str(e))
        bridge
          .request("tools/call", Json.Obj("name" -> Json.Str("report_view_status"), "arguments" -> Json.Obj(fields*)))
          .foreach(result =>
            result.asObject.flatMap(_.get("structuredContent")).flatMap(_.asObject).flatMap(_.get("serverSent")).flatMap(_.asNumber)
              .foreach(n => stats.update(_.copy(serverSent = Some(n.value.longValue))))
          )
        updateModelContext(stateName, s)
    }

  /** MCP Apps' native channel to the model: overwritten each time; the host passes on the latest. */
  private def updateModelContext(stateName: String, s: Stats): Unit =
    val text =
      s"OpenSpaces $viewKind view (${viewId.getOrElse("")}): $stateName; ${s.received} live messages received" +
        s.serverSent.fold("")(n => s" (server sent $n)") + s", ${s.renders} renders" +
        lastChange.fold("")(c => s"; showing: $c") + lastError.fold("")(e => s"; last error: $e") +
        ". Verify independently with get_view_diagnostics."
    if text != lastContext then
      lastContext = text
      bridge.request("ui/update-model-context", Json.Obj("content" -> Json.Arr(Json.Obj("type" -> Json.Str("text"), "text" -> Json.Str(text)))))
        .failed.foreach(_ => ()) // a host may refuse it; the server-side report still counts

object LiveLink:
  /** What `live_ticket` returns. */
  final case class LiveTicket(ticket: String, url: String, viewId: String) derives JsonDecoder

  enum State:
    case Connecting
    case Live
    case Reconnecting(reason: String)

  final case class Stats(received: Long = 0, applied: Long = 0, changes: Long = 0, renders: Long = 0, decodeErrors: Long = 0, serverSent: Option[Long] = None)

  /** One line of numbers for the view's footer. */
  def statsLine(s: Stats): String =
    s"Received ${s.received} · ${s.changes} changes · rendered ${s.renders}" + s.serverSent.fold("")(n => s" · server had sent $n at last check") +
      (if s.decodeErrors > 0 then s" · ${s.decodeErrors} unreadable" else "")
