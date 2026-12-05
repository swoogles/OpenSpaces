package co.wtf.openspaces

import co.wtf.openspaces.auth.AdminConfig
import co.wtf.openspaces.discussions.DiscussionState
import co.wtf.openspaces.github.GitHubTokenResolver
import co.wtf.openspaces.mcp.OpenSpacesMcp
import co.wtf.openspaces.mcp.oauth.*
import co.wtf.openspaces.weather.WeatherService
import com.jamesward.ziohttp.mcp.client.{AuthorizationHandler, McpClient, McpClientConfig, McpClientError, OAuthAuthorizationCode}
import zio.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

/** The MCP authorization server, end to end on a real port: by hand, and with the library's client. */
object McpOAuthSpec extends ZIOSpecDefault:

  private val key = "0123456789abcdef0123456789abcdef-test-only".getBytes("UTF-8")
  private val tokens = SignedTokens(key)
  private val verifier = "a" * 43 + "-verifier_0123456789"
  private val challenge = SignedTokens.pkceChallenge(verifier)

  /** A server on a free port, signing users in as `login` (GitHub is stood in for). */
  private def serve(login: String): ZIO[OpenSpacesMcp.Env & Client & Scope, Throwable, String] =
    for
      port  <- ZIO.attemptBlocking { val s = java.net.ServerSocket(0); try s.getLocalPort finally s.close() }
      base   = s"http://127.0.0.1:$port"
      oauth <- ZIO.serviceWithZIO[Client](McpOAuth.make(base, key, GitHubLogin.test(login), _, allowLoopbackMetadata = true))
      env   <- ZIO.environment[OpenSpacesMcp.Env]
      // A client's own metadata document (CIMD), as a client would host it.
      cimd   = Routes(Method.GET / "client.json" -> handler(Response.json(Json.Obj(
                 "client_id" -> Json.Str(s"$base/client.json"),
                 "client_name" -> Json.Str("Metadata Client"),
                 "redirect_uris" -> Json.Arr(Json.Str("http://127.0.0.1:3000/callback")),
               ).toJson)))
      // The app's `/callback`, as far as MCP sign-ins go: GitHub returns there, and it forwards.
      appCallback = Routes(Method.GET / "callback" -> handler((req: Request) =>
                      McpOAuth.forwardGitHubCallback(req).getOrElse(Response.status(Status.NotFound))))
      _     <- (Server.install(OpenSpacesMcp.routes(base, oauth).provideEnvironment(env) ++ cimd ++ appCallback) *> ZIO.never)
                 .provideSome[Scope](Server.defaultWith(_.port(port)))
                 .forkScoped
      _     <- ZIO.serviceWithZIO[Client](_.batched(Request.get(URL.decode(s"$base/.well-known/oauth-authorization-server").toOption.get)))
                 .retry(Schedule.spaced(100.millis) && Schedule.recurs(50))
    yield base

  private def url(s: String): URL = URL.decode(s).toOption.get

  private def location(r: Response): String = r.rawHeader("location").getOrElse("")

  private def query(location: String): Map[String, String] =
    url(location).queryParams.map.map((k, v) => k -> v.headOption.getOrElse("")).toMap

  /** What a browser does on our pages: show consent, press a button, follow GitHub back. */
  private def browser(base: String, approve: Boolean): AuthorizationHandler = new AuthorizationHandler:
    def authorize(client: Client, authorizationUrl: URL): IO[McpClientError, Map[String, String]] =
      walk(client, base, authorizationUrl, approve).map(query).mapError(e => McpClientError.Auth(e.getMessage))

  private def walk(client: Client, base: String, authorizationUrl: URL, approve: Boolean): Task[String] =
    for
      consent  <- client.batched(Request.get(authorizationUrl))
      html     <- consent.body.asString
      request  <- ZIO.fromOption("name=\"request\" value=\"([^\"]+)\"".r.findFirstMatchIn(html).map(_.group(1)))
                    .orElseFail(Exception(s"no consent form (${consent.status.code}): $html"))
      // The browser sends back the cookie the consent page set.
      cookie    = consent.rawHeader("set-cookie").map(_.takeWhile(_ != ';')).getOrElse("")
      decided  <- client.batched(Request.post(url(s"$base/oauth/authorize"), Body.fromURLEncodedForm(Form(
                    FormField.simpleField("request", request),
                    FormField.simpleField("decision", if approve then "approve" else "deny"),
                  ))).addHeader(Header.Custom("Cookie", cookie)))
      // A browser repeats a POST on 307/308; the consent answer must be 303 so GitHub gets a GET.
      _        <- ZIO.fail(Exception(s"consent POST answered ${decided.status.code}, not 303")).when(decided.status != Status.SeeOther)
      // GitHub must be asked to return to the registered `/callback` exactly (no sub-path).
      _        <- ZIO.fail(Exception(s"GitHub return address isn't $base/callback: ${location(decided)}"))
                    .when(approve && !location(decided).startsWith(s"$base/callback?"))
      callback <- if !approve then ZIO.succeed(decided) else client.batched(Request.get(url(location(decided))))
      // `/callback` forwards an MCP sign-in to `/callback/mcp`, which sends the browser back to the client.
      finished <- if approve && location(callback).startsWith("/callback/mcp?") then client.batched(Request.get(url(base + location(callback))))
                  else ZIO.succeed(callback)
    yield location(finished)

  private def form(fields: (String, String)*) = Body.fromURLEncodedForm(Form(fields.map(FormField.simpleField(_, _))*))

  private def json(r: Response): Task[Json.Obj] = r.body.asString.flatMap(b => ZIO.fromEither(b.fromJson[Json.Obj]).mapError(Exception(_)))

  private def str(o: Json.Obj, k: String): String = o.get(k).flatMap(_.asString).getOrElse("")

  /** Register, sign in and trade the code: the token response, plus the code (to try reusing it). */
  private def signIn(client: Client, base: String): Task[(Json.Obj, String, String)] =
    for
      reg      <- client.batched(Request.post(url(s"$base/oauth/register"), Body.fromString(
                    """{"client_name":"Test client","redirect_uris":["http://127.0.0.1:3000/callback"]}""")))
      clientId <- json(reg).map(str(_, "client_id"))
      back     <- walk(client, base, url(s"$base/oauth/authorize?response_type=code&client_id=$clientId" +
                    s"&redirect_uri=http%3A%2F%2F127.0.0.1%3A3000%2Fcallback&code_challenge=$challenge" +
                    s"&code_challenge_method=S256&state=xyz&resource=${java.net.URLEncoder.encode(s"$base/mcp", "UTF-8")}"), approve = true)
      params    = query(back)
      tokenRes <- client.batched(Request.post(url(s"$base/oauth/token"), form(
                    "grant_type" -> "authorization_code", "code" -> params("code"), "client_id" -> clientId,
                    "redirect_uri" -> "http://127.0.0.1:3000/callback", "code_verifier" -> verifier)))
      issued   <- json(tokenRes)
      _        <- ZIO.fail(Exception(s"no state/iss round trip: $params")).unless(params.get("state").contains("xyz") && params.get("iss").contains(base))
    yield (issued, params("code"), clientId)

  private def callMcp(client: Client, base: String, token: String, method: String): Task[Response] =
    client.batched(
      Request.post(url(s"$base/mcp"), Body.fromString(Json.Obj("jsonrpc" -> Json.Str("2.0"), "id" -> Json.Num(1), "method" -> Json.Str(method), "params" -> Json.Obj()).toJson))
        .addHeader(Header.ContentType(MediaType.application.json))
        .addHeader(Header.Accept(MediaType.application.json, MediaType.text.`event-stream`))
        .addHeader(Header.Custom("MCP-Protocol-Version", "2025-11-25"))
        .addHeader(Header.Authorization.Bearer(token)),
    )

  override def spec = suite("MCP OAuth")(
    suite("pieces")(
      test("signed values verify for their own purpose only, and not once tampered with") {
        val grant = AccessGrant("alice", "c", "https://x/mcp", None, 9999999999L)
        val signed = tokens.sign(Purpose.Access, grant)
        val tampered = signed.replaceFirst("\\.", "A.")
        assertTrue(
          tokens.verify[AccessGrant](Purpose.Access, signed) == Right(grant),
          tokens.verify[AccessGrant](Purpose.Refresh, signed).isLeft,
          tokens.verify[AccessGrant](Purpose.Access, tampered).isLeft,
          SignedTokens(("x" * 40).getBytes).verify[AccessGrant](Purpose.Access, signed).isLeft,
        )
      },
      test("PKCE S256 matches the RFC 7636 example, and rejects short verifiers") {
        assertTrue(
          SignedTokens.pkceChallenge("dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk") == "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM",
          SignedTokens.pkceMatches(verifier, challenge),
          !SignedTokens.pkceMatches("short", SignedTokens.pkceChallenge("short")),
        )
      },
      test("claude.ai's client is pinned, so it resolves without fetching its (Cloudflare-guarded) document") {
        for
          resolver <- ZIO.serviceWithZIO[Client](ClientResolver.make(tokens, _))
          claude   <- resolver.resolve("https://claude.ai/oauth/mcp-oauth-client-metadata")
        yield assertTrue(claude.redirectUris == List("https://claude.ai/api/mcp/auth_callback"), claude.name == "Claude")
      },
      test("registration accepts https and loopback http redirects, public clients only") {
        assertTrue(
          ClientResolver.acceptableRedirect("https://claude.ai/api/mcp/auth_callback"),
          ClientResolver.acceptableRedirect("http://127.0.0.1:33418/callback"),
          !ClientResolver.acceptableRedirect("http://evil.example/callback"),
          !ClientResolver.acceptableRedirect("https://ok.example/cb#frag"),
          !ClientResolver.acceptableRedirect("javascript:alert(1)"),
        )
      },
    ),
    test("metadata, then /mcp refuses no token with a pointer to its resource metadata") {
      for
        base   <- serve("alice")
        client <- ZIO.service[Client]
        meta   <- client.batched(Request.get(url(s"$base/.well-known/oauth-authorization-server"))).flatMap(json)
        bare   <- client.batched(Request.post(url(s"$base/mcp"), Body.fromString("""{"jsonrpc":"2.0","id":1,"method":"tools/list"}"""))
                    .addHeader(Header.ContentType(MediaType.application.json)))
        prm    <- client.batched(Request.get(url(s"$base/.well-known/oauth-protected-resource/mcp"))).flatMap(json)
      yield assertTrue(
        str(meta, "issuer") == base,
        str(meta, "token_endpoint") == s"$base/oauth/token",
        meta.get("code_challenge_methods_supported").contains(Json.Arr(Json.Str("S256"))),
        bare.status == Status.Unauthorized,
        bare.rawHeader("www-authenticate").exists(_.contains("resource_metadata")),
        str(prm, "resource") == s"$base/mcp",
        prm.get("authorization_servers").contains(Json.Arr(Json.Str(base))),
      )
    },
    test("by hand: register, consent, GitHub, code, token; the token works on /mcp and refreshes") {
      for
        base               <- serve("alice")
        client             <- ZIO.service[Client]
        signedIn           <- signIn(client, base)
        (issued, code, cid) = signedIn
        access              = str(issued, "access_token")
        tools              <- callMcp(client, base, access, "tools/list")
        reused             <- client.batched(Request.post(url(s"$base/oauth/token"), form(
                                "grant_type" -> "authorization_code", "code" -> code, "client_id" -> cid,
                                "redirect_uri" -> "http://127.0.0.1:3000/callback", "code_verifier" -> verifier))).flatMap(json)
        refreshed          <- client.batched(Request.post(url(s"$base/oauth/token"), form(
                                "grant_type" -> "refresh_token", "refresh_token" -> str(issued, "refresh_token"), "client_id" -> cid))).flatMap(json)
        again              <- callMcp(client, base, str(refreshed, "access_token"), "tools/list")
        forged             <- callMcp(client, base, access.dropRight(2) + "xx", "tools/list")
      yield assertTrue(
        access.startsWith("osat_"),
        issued.get("expires_in").contains(Json.Num(3600)),
        tools.status == Status.Ok,
        str(reused, "error") == "invalid_grant", // a code works once
        str(refreshed, "access_token").startsWith("osat_"),
        again.status == Status.Ok,
        forged.status == Status.Unauthorized,
      )
    },
    test("a wrong PKCE verifier, an unregistered return address, and declining are all refused") {
      for
        base     <- serve("alice")
        client   <- ZIO.service[Client]
        reg      <- client.batched(Request.post(url(s"$base/oauth/register"), Body.fromString(
                      """{"redirect_uris":["http://127.0.0.1:3000/callback"]}"""))).flatMap(json)
        cid       = str(reg, "client_id")
        authorize = (redirect: String) => url(s"$base/oauth/authorize?response_type=code&client_id=$cid" +
                      s"&redirect_uri=${java.net.URLEncoder.encode(redirect, "UTF-8")}&code_challenge=$challenge&code_challenge_method=S256&state=s")
        back     <- walk(client, base, authorize("http://127.0.0.1:3000/callback"), approve = true)
        badPkce  <- client.batched(Request.post(url(s"$base/oauth/token"), form(
                      "grant_type" -> "authorization_code", "code" -> query(back)("code"), "client_id" -> cid,
                      "redirect_uri" -> "http://127.0.0.1:3000/callback", "code_verifier" -> ("b" * 50)))).flatMap(json)
        elsewhere <- client.batched(Request.get(authorize("https://attacker.example/steal")))
        declined <- walk(client, base, authorize("http://127.0.0.1:3000/callback"), approve = false)
        badReg   <- client.batched(Request.post(url(s"$base/oauth/register"), Body.fromString(
                      """{"redirect_uris":["http://attacker.example/cb"]}""")))
      yield assertTrue(
        str(badPkce, "error") == "invalid_grant",
        elsewhere.status == Status.BadRequest,
        elsewhere.rawHeader("location").isEmpty, // never redirect to an unregistered address
        query(declined).get("error").contains("access_denied"),
        badReg.status == Status.BadRequest,
      )
    },
    test("approving from another page, without the consent page's cookie, is refused (login CSRF)") {
      for
        base    <- serve("alice")
        client  <- ZIO.service[Client]
        reg     <- client.batched(Request.post(url(s"$base/oauth/register"), Body.fromString(
                     """{"redirect_uris":["https://attacker.example/cb"]}"""))).flatMap(json)
        // The attacker opens the consent page for their own client and copies the signed request...
        consent <- client.batched(Request.get(url(s"$base/oauth/authorize?response_type=code&client_id=${str(reg, "client_id")}" +
                     s"&redirect_uri=https%3A%2F%2Fattacker.example%2Fcb&code_challenge=$challenge&code_challenge_method=S256")))
        html    <- consent.body.asString
        request  = "name=\"request\" value=\"([^\"]+)\"".r.findFirstMatchIn(html).map(_.group(1)).getOrElse("")
        // ...and has the victim's browser post it from another site: no consent cookie comes along.
        forged  <- client.batched(Request.post(url(s"$base/oauth/authorize"), form("request" -> request, "decision" -> "approve")))
      yield assertTrue(
        consent.rawHeader("set-cookie").map(_.toLowerCase).exists(c => c.contains("httponly") && c.contains("samesite=strict")),
        forged.status == Status.BadRequest,
        forged.rawHeader("location").isEmpty,
      )
    },
    test("a user awaiting approval gets access_denied, not a code") {
      for
        base   <- serve("pendingbob")
        client <- ZIO.service[Client]
        result <- signIn(client, base).exit
        reg    <- client.batched(Request.post(url(s"$base/oauth/register"), Body.fromString(
                    """{"redirect_uris":["http://127.0.0.1:3000/callback"]}"""))).flatMap(json)
        back   <- walk(client, base, url(s"$base/oauth/authorize?response_type=code&client_id=${str(reg, "client_id")}" +
                    s"&redirect_uri=http%3A%2F%2F127.0.0.1%3A3000%2Fcallback&code_challenge=$challenge&code_challenge_method=S256"), approve = true)
      yield assertTrue(result.isFailure, query(back).get("error").contains("access_denied"), !query(back).contains("code"))
    },
    test("the library's MCP client signs in with Dynamic Client Registration and acts as the user") {
      for
        base   <- serve("alice")
        mcp    <- McpClient.connect(McpClientConfig(s"$base/mcp", oauth = Some(OAuthAuthorizationCode(authorization = browser(base, approve = true)))))
        result <- mcp.callTool("my_schedule")
      yield assertTrue(result.structuredContent.flatMap(_.asObject).flatMap(_.get("you")).contains(Json.Str("alice")))
    },
    test("the library's MCP client signs in with a Client ID Metadata Document") {
      for
        base   <- serve("alice")
        mcp    <- McpClient.connect(McpClientConfig(s"$base/mcp", oauth = Some(OAuthAuthorizationCode(
                    clientMetadataUrl = Some(s"$base/client.json"),
                    authorization = browser(base, approve = true),
                  ))))
        tools  <- mcp.listTools
      yield assertTrue(tools.exists(_.name.toString == "my_schedule"))
    },
  ).provideSome[Scope](
    Client.default,
    InMemoryDiscussionDb.storeLayer(DiscussionState.example),
    TestLayers.activityServiceLayer,
    TestLayers.lightningTalkServiceLayer,
    TestLayers.hackathonProjectServiceLayer,
    TestLayers.userRepositoryLayer, // logins starting with "pending" aren't approved
    co.wtf.openspaces.auth.AuthenticatedTicketService.layer, TestChaosControl.layer,
    GitHubTokenResolver.testLayer,
    ZLayer.succeed(AdminConfig(Set.empty, "access-requests")),
    ZLayer.succeed[WeatherService]((_, _) => ZIO.succeed(Nil)),
  ) @@ TestAspect.withLiveClock @@ TestAspect.sequential @@ TestAspect.timeout(60.seconds)
