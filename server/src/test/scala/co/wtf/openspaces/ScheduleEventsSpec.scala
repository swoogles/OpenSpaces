package co.wtf.openspaces

import co.wtf.openspaces.activities.ActivityState
import co.wtf.openspaces.auth.AdminConfig
import co.wtf.openspaces.discussions.{Discussion, DiscussionState}
import co.wtf.openspaces.github.GitHubTokenResolver
import co.wtf.openspaces.mcp.{OpenSpacesMcp, ScheduleEvents}
import co.wtf.openspaces.mcp.oauth.{GitHubLogin, McpOAuth}
import co.wtf.openspaces.mcp.ScheduleEvents.*
import co.wtf.openspaces.weather.WeatherService
import com.jamesward.ziohttp.mcp.*
import com.jamesward.ziohttp.mcp.client.{McpClientConfig, McpEventsClient}
import neotype.unwrap
import zio.*
import zio.http.*
import zio.json.ast.Json
import zio.test.*

object ScheduleEventsSpec extends ZIOSpecDefault:

  private val slots = DiscussionState.example.slots
  private val time  = slots.head.slots.head
  private val king  = RoomSlot(time.rooms.head, time.time)
  private val other = RoomSlot(time.rooms(1), time.time)

  private def topic(id: Long, slot: Option[RoomSlot]) =
    Discussion(Topic.unsafeMake(s"Topic number $id"), Person("alice"), TopicId(id), GlyphiconUtils.names(0), roomSlot = slot)

  private def snapshot(topics: Discussion*) =
    Snapshot(DiscussionState(slots, topics.map(t => t.id -> t).toMap), ActivityState.empty)

  override def spec = suite("ScheduleEvents")(
    suite("comparing snapshots")(
      test("scheduling, moving and unscheduling are schedule changes, with where it was and is") {
        val c = changes(
          snapshot(topic(1, None), topic(2, Some(king)), topic(3, Some(other))),
          snapshot(topic(1, Some(king)), topic(2, Some(other)), topic(3, None)),
        )
        assertTrue(
          c.scheduleChanged.map(e => (e.topicId, e.from.map(_.room), e.to.map(_.room))) ==
            List((1L, None, Some(king.room.name)), (2L, Some(king.room.name), Some(other.room.name)), (3L, Some(other.room.name), None)),
          c.proposed.isEmpty,
        )
      },
      test("a new topic is proposed, and a scheduled one is also a schedule change") {
        val c = changes(snapshot(), snapshot(topic(1, None), topic(2, Some(king))))
        assertTrue(
          c.proposed.map(_.topicId) == List(1L, 2L),
          c.scheduleChanged.map(_.topicId) == List(2L),
        )
      },
      test("deleting a scheduled topic takes it off the schedule; nothing else changes") {
        val c = changes(snapshot(topic(1, Some(king)), topic(2, None)), snapshot(topic(2, None)))
        assertTrue(
          c.scheduleChanged.map(e => (e.topicId, e.to)) == List((1L, None)),
          c.proposed.isEmpty,
          changes(snapshot(topic(2, None)), snapshot(topic(2, None))) == Changes(Nil, Nil, Nil),
        )
      },
      test("the same change gets the same event id") {
        val a = changes(snapshot(topic(1, None)), snapshot(topic(1, Some(king)))).scheduleChanged.head
        val b = changes(snapshot(topic(1, Some(other))), snapshot(topic(1, Some(king)))).scheduleChanged.head
        assertTrue(a.eventId == b.eventId, a.eventId.startsWith("topic-1-"))
      },
    ),
    test("subscribers get events over HTTP, filtered by topic id, with GitHub-token auth") {
      for
        scheduleBuf <- McpEventBuffer.make[TopicScheduleChanged]()
        proposedBuf <- McpEventBuffer.make[TopicProposed]()
        activityBuf <- McpEventBuffer.make[ActivityCreated]()
        events       = ScheduleEvents(scheduleBuf, proposedBuf, activityBuf)
        env         <- ZIO.environment[OpenSpacesMcp.Env]
        oauth       <- ZIO.serviceWithZIO[Client](c => McpOAuth.make("https://openspaces.test", ("k" * 40).getBytes, GitHubLogin.test("alice"), c))
        port        <- Server.install(OpenSpacesMcp.routes("https://openspaces.test", oauth, Some(events.extension)).provideEnvironment(env))
        client      <- McpEventsClient.connect(
                         McpClientConfig(s"http://127.0.0.1:$port/mcp", headers = Headers(Header.Authorization.Bearer("test_token_alice"))),
                       )
        listed      <- client.listAll
        received    <- client
                         .subscribe(McpEventName("topic.schedule_changed"), Json.Obj("topicIds" -> Json.Arr(Json.Num(2))))
                         .collect { case McpEventSignal.Event(e) => e.data }
                         .take(1)
                         .runCollect
                         .fork
        _           <- ZIO.sleep(500.millis) // let the subscription start before emitting
        _           <- events.emit(changes(snapshot(topic(1, None), topic(2, None)), snapshot(topic(1, Some(king)), topic(2, Some(other)))))
        delivered   <- received.join.timeoutFail(new Exception("no event delivered"))(10.seconds)
      yield assertTrue(
        listed.map(_.name.value).toSet == Set("topic.schedule_changed", "topic.proposed", "activity.created"),
        delivered.size == 1,
        delivered.head.asObject.flatMap(_.get("topicId")).contains(Json.Num(2)), // topic 1 was filtered out
      )
    }.provide(
      Server.defaultWith(_.port(0)),
      Client.default,
      Scope.default,
      InMemoryDiscussionDb.storeLayer(DiscussionState(slots, Map.empty)),
      TestLayers.activityServiceLayer,
      TestLayers.lightningTalkServiceLayer,
      TestLayers.hackathonProjectServiceLayer,
      TestLayers.userRepositoryLayer,
      GitHubTokenResolver.testLayer,
      ZLayer.succeed(AdminConfig(Set.empty, "access-requests")),
      ZLayer.succeed[WeatherService]((_, _) => ZIO.succeed(Nil)),
    ) @@ TestAspect.withLiveClock,
  )
