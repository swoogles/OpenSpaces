package co.wtf.openspaces

import co.wtf.openspaces.auth.AdminConfig
import co.wtf.openspaces.discussions.{Discussion, DiscussionState, Feedback, VotePosition}
import co.wtf.openspaces.github.GitHubTokenResolver
import co.wtf.openspaces.mcp.OpenSpacesMcp
import co.wtf.openspaces.mcp.oauth.{GitHubLogin, McpOAuth}
import co.wtf.openspaces.weather.{DailyForecast, WeatherService}
import zio.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

/** Drives the real `/mcp` routes with JSON-RPC requests. */
object McpSpec extends ZIOSpecDefault:

  private val slots = DiscussionState.example.slots
  private val time  = slots.head.slots.head
  private val slot  = RoomSlot(time.rooms.head, time.time)

  private val scheduled =
    Discussion(Topic.unsafeMake("Scheduled topic"), Person("alice"), TopicId(1), GlyphiconUtils.names(0), roomSlot = Some(slot))
  private val unscheduled =
    Discussion(Topic.unsafeMake("Unscheduled topic"), Person("bob"), TopicId(2), GlyphiconUtils.names(1), roomSlot = None)
      .copy(interestedParties = Set(Feedback(Person("alice"), VotePosition.Interested)))
  private val state = DiscussionState(slots, Map(scheduled.id -> scheduled, unscheduled.id -> unscheduled))

  private val oauthLayer: ZLayer[Client, Nothing, McpOAuth] =
    ZLayer.fromZIO(ZIO.serviceWithZIO[Client](c =>
      McpOAuth.make("https://openspaces.test", "0123456789abcdef0123456789abcdef-test".getBytes, GitHubLogin.test("alice"), c)))

  private def rpcRaw(method: String, params: Json.Obj = Json.Obj(), token: Option[String] = None) =
    val body = Json.Obj("jsonrpc" -> Json.Str("2.0"), "id" -> Json.Num(1), "method" -> Json.Str(method), "params" -> params)
    val request = Request
      .post(URL(Path.root / "mcp"), Body.fromString(body.toJson))
      .addHeader(Header.ContentType(MediaType.application.json))
      .addHeader(Header.Accept(MediaType.application.json, MediaType.text.`event-stream`))
      .addHeader(Header.Custom("MCP-Protocol-Version", "2025-11-25"))
    val withAuth = token.fold(request)(t => request.addHeader(Header.Authorization.Bearer(t)))
    ZIO.serviceWithZIO[McpOAuth](oauth => OpenSpacesMcp.routes("https://openspaces.test", oauth).runZIO(withAuth))

  private def rpc(method: String, params: Json.Obj = Json.Obj(), token: Option[String] = None) =
    for
      response <- rpcRaw(method, params, token)
      text     <- response.body.asString
      json     <- ZIO.fromEither(text.fromJson[Json]).mapError(e => new Exception(s"$e: $text"))
    yield json

  private def field(json: Json, path: String*): Option[Json] =
    path.foldLeft(Option(json))((acc, key) => acc.flatMap(_.asObject).flatMap(_.get(key)))

  private def errorCode(json: Json): Option[BigDecimal] =
    field(json, "error", "code").flatMap(_.asNumber).map(_.value)

  private def callTool(name: String, args: Json.Obj, token: String) =
    rpc("tools/call", Json.Obj("name" -> Json.Str(name), "arguments" -> args), Some(token))

  override def spec = suite("MCP server")(
    test("without a token, /mcp answers 401 with a pointer to its OAuth metadata, so clients sign in") {
      for response <- rpcRaw("initialize", Json.Obj("protocolVersion" -> Json.Str("2025-11-25"), "capabilities" -> Json.Obj(),
          "clientInfo" -> Json.Obj("name" -> Json.Str("spec"), "version" -> Json.Str("1"))))
      yield assertTrue(
        response.status == Status.Unauthorized,
        response.rawHeader("www-authenticate").exists(_.contains("https://openspaces.test/.well-known/oauth-protected-resource/mcp")),
      )
    },
    test("tools/list without a token is refused") {
      for response <- rpcRaw("tools/list")
      yield assertTrue(response.status == Status.Unauthorized)
    },
    test("an unknown token, and a token for a user awaiting approval, are refused") {
      for
        bogus   <- rpcRaw("tools/list", token = Some("not-a-github-token"))
        pending <- rpcRaw("tools/list", token = Some("test_token_pendingperson"))
      yield assertTrue(bogus.status == Status.Unauthorized, pending.status == Status.Unauthorized)
    },
    test("an approved user sees the read-only tools") {
      for json <- rpc("tools/list", token = Some("test_token_alice"))
      yield
        val names = field(json, "result", "tools").flatMap(_.asArray).toList.flatten.flatMap(t => field(t, "name")).collect { case Json.Str(n) => n }
        assertTrue(names.toSet == Set("my_schedule", "find_topics", "list_topics", "get_schedule", "weather_forecast", "list_activities", "list_lightning_talks", "list_hackathon_projects", "show_schedule", "schedule_state", "live_ticket", "set_chaos", "report_view_status", "get_view_diagnostics", "show_latest_update"))
    },
    test("list_topics filters by scheduled and reports the room") {
      for
        json <- callTool("list_topics", Json.Obj("scheduled" -> Json.Bool(true)), "test_token_boss")
        topics = field(json, "result", "structuredContent", "topics").flatMap(_.asArray).toList.flatten
      yield assertTrue(
        topics.size == 1,
        field(topics.head, "title").contains(Json.Str("Scheduled topic")),
        field(topics.head, "scheduledAt", "room").contains(Json.Str(slot.room.name)),
      )
    },
    test("find_topics matches every word against title and facilitator, ignoring case") {
      val titles = (q: String) => OpenSpacesMcp.findTopics(state, q).topics.map(_.title)
      assertTrue(
        titles("UNSCHEDULED") == List("Unscheduled topic"),
        titles("topic bob") == List("Unscheduled topic"),
        titles("topic").size == 2,
        titles("kubernetes").isEmpty,
      )
    },
    test("my_schedule answers for the token's owner") {
      val titles = (json: Json, key: String) =>
        field(json, "result", "structuredContent", key).flatMap(_.asArray).toList.flatten.flatMap(t => field(t, "title")).collect { case Json.Str(t) => t }
      for
        alice <- callTool("my_schedule", Json.Obj(), "test_token_alice")
        boss  <- callTool("my_schedule", Json.Obj(), "test_token_boss")
      yield assertTrue(
        field(alice, "result", "structuredContent", "you").contains(Json.Str("alice")),
        titles(alice, "facilitating") == List("Scheduled topic"),
        titles(alice, "interestedIn") == List("Unscheduled topic"),
        field(boss, "result", "structuredContent", "you").contains(Json.Str("boss")),
        titles(boss, "facilitating").isEmpty,
        titles(boss, "interestedIn").isEmpty,
      )
    },
    test("weather_forecast passes the day range through and returns the forecast") {
      for json <- callTool("weather_forecast", Json.Obj("start" -> Json.Str("2026-03-03"), "days" -> Json.Num(2)), "test_token_alice")
      yield
        val days = field(json, "result", "structuredContent", "days").flatMap(_.asArray).toList.flatten
        assertTrue(
          days.flatMap(d => field(d, "date")) == List(Json.Str("2026-03-03"), Json.Str("2026-03-04")),
          field(days.head, "conditions").contains(Json.Str("snow")),
        )
    },
    test("show_schedule names its view, and schedule_state is for views only") {
      for json <- rpc("tools/list", token = Some("test_token_alice"))
      yield
        val tools = field(json, "result", "tools").flatMap(_.asArray).toList.flatten
        def ui(name: String) = tools.find(t => field(t, "name").contains(Json.Str(name))).flatMap(t => field(t, "_meta", "ui"))
        assertTrue(
          ui("show_schedule").flatMap(u => field(u, "resourceUri")).contains(Json.Str("ui://openspaces/schedule")),
          ui("schedule_state").flatMap(u => field(u, "visibility")).contains(Json.Arr(Json.Str("app"))),
        )
    },
    test("the schedule view loads the app's own stylesheet and script, and its CSP allows exactly those") {
      for json <- rpc("resources/read", Json.Obj("uri" -> Json.Str("ui://openspaces/schedule")), Some("test_token_alice"))
      yield
        val item = field(json, "result", "contents").flatMap(_.asArray).flatMap(_.headOption)
        val html = item.flatMap(i => field(i, "text")).collect { case Json.Str(t) => t }.getOrElse("")
        val domains = item.flatMap(i => field(i, "_meta", "ui", "csp", "resourceDomains")).flatMap(_.asArray).toList.flatten
        assertTrue(
          item.flatMap(i => field(i, "mimeType")).contains(Json.Str("text/html;profile=mcp-app")),
          html.contains("<base href=\"https://openspaces.test/\">"),
          // Versioned by content, so a host's frame can't keep running an old bundle.
          "<script src=\"agentview\\.js\\?v=[0-9a-f]{16}\"></script>".r.findFirstIn(html).isDefined,
          "href=\"styles\\.css\\?v=[0-9a-f]{16}\"".r.findFirstIn(html).isDefined,
          domains.contains(Json.Str("https://openspaces.test")),
          item.flatMap(i => field(i, "_meta", "ui", "csp", "connectDomains")).contains(Json.Arr(Json.Str("wss://openspaces.test"))),
        )
    },
    test("show_schedule's text is a Markdown schedule with a link to the web app") {
      for json <- callTool("show_schedule", Json.Obj(), "test_token_alice")
      yield
        val text = field(json, "result", "content").flatMap(_.asArray).flatMap(_.headOption).flatMap(c => field(c, "text")).collect { case Json.Str(t) => t }.getOrElse("")
        assertTrue(
          text.contains(s"${slot.room.name}: Scheduled topic (alice)"),
          text.contains("1 proposed topics aren't scheduled yet."),
          text.contains("https://openspaces.test/#schedule"),
        )
    },
    test("set_chaos: refused for non-admins, applied for an admin, unknown modes rejected") {
      val request = (mode: String, on: Boolean) => Json.Obj("mode" -> Json.Str(mode), "on" -> Json.Bool(on))
      for
        alice   <- callTool("set_chaos", request("schedule", true), "test_token_alice")
        boss    <- callTool("set_chaos", request("Schedule", true), "test_token_boss")
        unknown <- callTool("set_chaos", request("everything", true), "test_token_boss")
        status  <- ZIO.serviceWithZIO[ChaosControl](_.status)
      yield assertTrue(
        field(alice, "result", "isError").contains(Json.Bool(true)),
        field(boss, "result", "structuredContent", "schedule").contains(Json.Bool(true)),
        // Points the model at the live view, so the user gets to watch.
        field(boss, "result", "structuredContent", "watch").exists(_.toString.contains("show_schedule")),
        field(unknown, "result", "isError").contains(Json.Bool(true)),
        status == ChaosControl.Status(schedule = true, full = false, hackathon = false),
      )
    },
    test("live_ticket gives the caller a WebSocket ticket for the app's socket") {
      for
        json    <- callTool("live_ticket", Json.Obj(), "test_token_alice")
        content  = field(json, "result", "structuredContent")
        ticket   = content.flatMap(c => field(c, "ticket")).collect { case Json.Str(t) => t }.getOrElse("")
        owner   <- ZIO.serviceWithZIO[co.wtf.openspaces.auth.AuthenticatedTicketService](_.use(Ticket(java.util.UUID.fromString(ticket)))).either
      yield assertTrue(
        content.flatMap(c => field(c, "url")).contains(Json.Str("wss://openspaces.test/discussions")),
        owner == Right(Person("alice")), // bound to the caller, like the web app's tickets
      )
    },
    test("schedule_state sends the shared snapshot, for the caller") {
      for json <- callTool("schedule_state", Json.Obj(), "test_token_alice")
      yield
        val snapshot = field(json, "result", "structuredContent").map(_.toJson).flatMap(_.fromJson[ScheduleSnapshot].toOption)
        assertTrue(
          snapshot.flatMap(_.you).contains(Person("alice")),
          snapshot.map(_.discussionState.data.keySet).contains(state.data.keySet),
          snapshot.map(_.slots).contains(state.slots),
        )
    },
    test("get_schedule puts the topic in its room and leaves the others empty") {
      val schedule = OpenSpacesMcp.schedule(state, day = Some(slot.timeSlot.startTime.toLocalDate.toString))
      val firstTime = schedule.days.head.times.find(_.start == slot.timeSlot.startTime.toLocalTime.toString).get
      assertTrue(
        schedule.days.size == 1,
        firstTime.rooms.find(_.room == slot.room.name).flatMap(_.topic).contains("Scheduled topic"),
        firstTime.rooms.count(_.topic.isDefined) == 1,
      )
    },
  ).provideShared(
    InMemoryDiscussionDb.storeLayer(state),
    TestLayers.activityServiceLayer,
    TestLayers.lightningTalkServiceLayer,
    TestLayers.hackathonProjectServiceLayer,
    TestLayers.userRepositoryLayer, // usernames starting with "pending" are not approved
    co.wtf.openspaces.auth.AuthenticatedTicketService.layer, TestChaosControl.layer,
    GitHubTokenResolver.testLayer,  // test_token_<login> resolves to <login>
    ZLayer.succeed(AdminConfig(Set("boss"), "access-requests")),
    // A stand-in forecast: one snowy day per requested day, starting at `start`.
    ZLayer.succeed[WeatherService]((start, days) =>
      ZIO.succeed(List.tabulate(days)(i => DailyForecast(start.plusDays(i.toLong).toString, "snow", Some(30), Some(10), Some(0.2), Some(3), Some(12)))),
    ),
    Scope.default,
    Client.default,
    oauthLayer,
  )
