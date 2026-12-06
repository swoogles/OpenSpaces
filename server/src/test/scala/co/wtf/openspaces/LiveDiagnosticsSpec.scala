package co.wtf.openspaces

import co.wtf.openspaces.LiveDiagnostics.{View, ViewReport}
import zio.test.*

import java.time.Instant

/** The one-line verdict an agent acts on: LIVE only with recent sends AND recent renders. */
object LiveDiagnosticsSpec extends ZIOSpecDefault:
  private val now = Instant.parse("2026-12-05T23:30:00Z")
  private val ms = now.toEpochMilli
  private def view(sent: Long = 0, sentAt: Vector[Long] = Vector.empty) =
    View("view-1", "latest", "alice", "openai-mcp/1.0.0", now.minusSeconds(60), connectedAt = Some(now.minusSeconds(58)), sent = sent, sentAt = sentAt,
      changesSent = math.max(0, sent - 6), lastChangeSentAt = sentAt.lastOption.filter(_ => sent > 6))
  private def report(received: Long, renders: Long, renderAgo: Long = 1000, error: Option[String] = None) =
    ViewReport("view-1", "live", received, received, 0, renders, Some(renders), Some(500), Some(renderAgo), Some("#9: Moved"), error)

  def spec = suite("LiveDiagnostics verdicts")(
    test("never connected after 15 s: blocked by CSP or network") {
      val v = view().copy(connectedAt = None)
      assertTrue(LiveDiagnostics.verdict(v, now).startsWith("NOT CONNECTED"))
    },
    test("recent sends, all received and rendered: LIVE, with the lag from server send to view receipt") {
      val v = view(sent = 9, sentAt = Vector.tabulate(9)(i => ms - 9000 + i * 1000)).copy(report = Some(report(9, 4)), reportedAt = Some(now))
      // message 9 was sent at ms - 1000; the view got it 500 ms before reporting at `now`: 500 ms lag
      assertTrue(LiveDiagnostics.verdict(v, now).startsWith("LIVE"), LiveDiagnostics.lagMs(v, now) == Some(500L))
    },
    test("received but the DOM didn't change: not rendering") {
      val v = view(sent = 9, sentAt = Vector.fill(9)(ms - 2000)).copy(report = Some(report(9, 0, renderAgo = 0)), reportedAt = Some(now))
      assertTrue(LiveDiagnostics.verdict(v, now).startsWith("RECEIVING, NOT RENDERING"))
    },
    test("server sent more than the view received: BEHIND") {
      val v = view(sent = 20, sentAt = Vector.fill(20)(ms - 2000)).copy(report = Some(report(9, 4)), reportedAt = Some(now))
      assertTrue(LiveDiagnostics.verdict(v, now).startsWith("BEHIND"))
    },
    test("no recent sends: idle, with a hint to turn on chaos") {
      val v = view(sent = 5, sentAt = Vector.fill(5)(ms - 120000)).copy(report = Some(report(5, 1)), reportedAt = Some(now))
      assertTrue(LiveDiagnostics.verdict(v, now).contains("set_chaos"))
    },
    test("only keep-alives recently (no changes): idle, not 'not rendering', and says chaos is off") {
      // 6 initial state messages plus keep-alives: messages flow, but nothing should re-render.
      val v = view(sent = 8, sentAt = Vector.fill(8)(ms - 5000)).copy(changesSent = 0, lastChangeSentAt = None, report = Some(report(8, 0, renderAgo = 0)), reportedAt = Some(now))
      val said = LiveDiagnostics.verdict(v, now, Some(ChaosControl.Status(schedule = false, full = false, hackathon = false)))
      assertTrue(said.startsWith("CONNECTED, idle"), said.contains("Chaos is off"))
    },
    test("socket closed: DISCONNECTED with the reason") {
      val v = view().copy(closedAt = Some(now), closeReason = Some("connection dropped"))
      assertTrue(LiveDiagnostics.verdict(v, now) startsWith "DISCONNECTED: connection dropped")
    },
  )
