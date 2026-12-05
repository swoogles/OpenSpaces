package co.wtf.openspaces

import co.wtf.openspaces.activities.ActivityState
import co.wtf.openspaces.auth.AdminConfig
import co.wtf.openspaces.discussions.{Discussion, DiscussionState}
import co.wtf.openspaces.github.GitHubTokenResolver
import co.wtf.openspaces.mcp.{InMemoryWebhookStore, OpenSpacesMcp, ScheduleEvents}
import co.wtf.openspaces.mcp.oauth.{GitHubLogin, McpOAuth}
import co.wtf.openspaces.mcp.ScheduleEvents.*
import co.wtf.openspaces.weather.WeatherService
import com.jamesward.ziohttp.mcp.*
import com.jamesward.ziohttp.mcp.client.{McpClientConfig, McpEventsClient}
import neotype.unwrap
import zio.*
import zio.http.*
import zio.json.*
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

  /** A 2026-07-28 request, as an events client sends one, signed in as alice (a GitHub token). */
  private def modernCall(port: Int, method: String, name: String, params: Json.Obj): ZIO[Client, Throwable, Json.Obj] =
    val meta = Json.Obj(
      McpMeta.ProtocolVersion    -> Json.Str("2026-07-28"),
      McpMeta.ClientCapabilities -> Json.Obj("extensions" -> Json.Obj(McpEvents.Id.value -> Json.Obj())),
    )
    val body = Json.Obj("jsonrpc" -> Json.Str("2.0"), "id" -> Json.Num(7), "method" -> Json.Str(method), "params" -> Json.Obj(params.fields :+ ("_meta" -> meta)))
    ZIO.scoped(
      ZClient.batched(
        Request.post(URL.decode(s"http://127.0.0.1:$port/mcp").toOption.get, Body.fromString(body.toJson))
          .addHeader(Header.ContentType(MediaType.application.json))
          .addHeader("accept", "application/json, text/event-stream")
          .addHeader(Negotiation.ProtocolVersionHeader, "2026-07-28")
          .addHeader(Negotiation.MethodHeader, method)
          .addHeader(Negotiation.NameHeader, name)
          .addHeader(Header.Authorization.Bearer("test_token_alice")),
      ).flatMap(_.body.asString).flatMap(s => ZIO.fromEither(s.fromJson[Json.Obj]).mapError(e => Exception(s"$e: $s"))),
    )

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
    test("a signed-in client subscribes a webhook; it is verified, then gets signed, filtered deliveries") {
      val secret = "whsec_" + java.util.Base64.getEncoder.encodeToString(Array.fill(32)(7.toByte))
      for
        received <- Queue.unbounded[(Map[String, String], String)]
        receiver  = Routes(Method.POST / "hooks" -> handler { (request: Request) =>
                      for
                        body <- request.body.asString.orDie
                        _    <- received.offer((request.headers.toList.map(h => h.headerName.toLowerCase -> h.renderedValue).toMap, body))
                        json  = body.fromJson[Json.Obj].toOption.get
                      yield
                        if json.get("type").flatMap(_.asString).contains("verification") then
                          Response.json(Json.Obj("challenge" -> json.get("challenge").get).toJson) // echo, as the spec asks
                        else Response.ok
                    })
        events   <- ScheduleEvents.make
        ext      <- events.withWebhooks(ScheduleEvents.webhookConfig.copy(targets = McpWebhookTargets.unrestricted))
        oauth    <- ZIO.serviceWithZIO[Client](c => McpOAuth.make("https://openspaces.test", ("k" * 40).getBytes, GitHubLogin.test("alice"), c))
        env      <- ZIO.environment[OpenSpacesMcp.Env]
        port     <- Server.install(OpenSpacesMcp.routes("https://openspaces.test", oauth, Some(ext)).provideEnvironment(env) ++ receiver)
        hook      = s"http://127.0.0.1:$port/hooks"
        result   <- modernCall(port, "events/subscribe", "topic.schedule_changed", Json.Obj(
                      "name"      -> Json.Str("topic.schedule_changed"),
                      "arguments" -> Json.Obj("topicIds" -> Json.Arr(Json.Num(2))),
                      "delivery"  -> Json.Obj("mode" -> Json.Str("webhook"), "url" -> Json.Str(hook), "secret" -> Json.Str(secret)),
                    ))
        verify   <- received.take.timeoutFail(new Exception("no verification POST"))(5.seconds)
        _        <- events.emit(changes(snapshot(topic(1, None), topic(2, None)), snapshot(topic(1, Some(king)), topic(2, Some(other)))))
        delivery <- received.take.timeoutFail(new Exception("no event delivery"))(10.seconds)
        extra    <- received.take.timeout(1.second) // topic 1 is filtered out
      yield
        val (headers, body) = delivery
        val mac = javax.crypto.Mac.getInstance("HmacSHA256")
        mac.init(javax.crypto.spec.SecretKeySpec(java.util.Base64.getDecoder.decode(secret.drop("whsec_".length)), "HmacSHA256"))
        val expected = "v1," + java.util.Base64.getEncoder.encodeToString(
          mac.doFinal(s"${headers("webhook-id")}.${headers("webhook-timestamp")}.$body".getBytes("UTF-8")))
        val data = body.fromJson[Json.Obj].toOption.flatMap(_.get("data")).flatMap(_.asObject)
        assertTrue(
          result.get("result").flatMap(_.asObject).flatMap(_.get("id")).isDefined,
          verify._2.contains("\"verification\""),
          headers("webhook-signature").split(' ').contains(expected), // signed with the subscriber's secret
          data.flatMap(_.get("topicId")).contains(Json.Num(2)),
          extra.isEmpty,
        )
    }.provide(
      Server.defaultWith(_.port(0)),
      Client.default,
      Scope.default,
      InMemoryWebhookStore.layer,
      InMemoryDiscussionDb.storeLayer(DiscussionState(slots, Map.empty)),
      TestLayers.activityServiceLayer,
      TestLayers.lightningTalkServiceLayer,
      TestLayers.hackathonProjectServiceLayer,
      TestLayers.userRepositoryLayer,
      co.wtf.openspaces.auth.AuthenticatedTicketService.layer, TestChaosControl.layer,
      GitHubTokenResolver.testLayer,
      ZLayer.succeed(AdminConfig(Set.empty, "access-requests")),
      ZLayer.succeed[WeatherService]((_, _) => ZIO.succeed(Nil)),
    ) @@ TestAspect.withLiveClock,
    test("subscribers get events over HTTP, filtered by topic id, with GitHub-token auth") {
      for
        scheduleBuf <- McpEventBuffer.make[TopicScheduleChanged]()
        proposedBuf <- McpEventBuffer.make[TopicProposed]()
        activityBuf <- McpEventBuffer.make[ActivityCreated]()
        events       = ScheduleEvents(scheduleBuf, proposedBuf, activityBuf)
        env         <- ZIO.environment[OpenSpacesMcp.Env]
        oauth       <- ZIO.serviceWithZIO[Client](c => McpOAuth.make("https://openspaces.test", ("k" * 40).getBytes, GitHubLogin.test("alice"), c))
        port        <- Server.install(OpenSpacesMcp.routes("https://openspaces.test", oauth, Some(events.pollAndPush)).provideEnvironment(env))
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
      co.wtf.openspaces.auth.AuthenticatedTicketService.layer, TestChaosControl.layer,
      GitHubTokenResolver.testLayer,
      ZLayer.succeed(AdminConfig(Set.empty, "access-requests")),
      ZLayer.succeed[WeatherService]((_, _) => ZIO.succeed(Nil)),
    ) @@ TestAspect.withLiveClock,
  )
