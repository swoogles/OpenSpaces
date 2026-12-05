package co.wtf.openspaces.mcp.oauth

import co.wtf.openspaces.auth.AdminConfig
import co.wtf.openspaces.db.UserRepository
import co.wtf.openspaces.github.GitHubTokenResolver
import com.jamesward.ziohttp.mcp.auth.{AuthError, AuthorizationServer, McpAuth, Principal, ResourceUri, TokenVerifier}
import zio.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json

import java.time.Instant

/** OpenSpaces as an OAuth 2.1 authorization server for MCP clients (the MCP authorization spec),
  * so Claude, ChatGPT and other connectors can sign people in with GitHub.
  *
  * Flow: the client registers (DCR) or names its metadata document (CIMD) → `/oauth/authorize`
  * shows a consent page → GitHub login → `/callback/mcp` issues a one-time code → `/oauth/token`
  * trades it, with the PKCE verifier, for an access token (1 hour) and a refresh token (30 days).
  * Only approved users and admins get tokens, and every request checks that again.
  *
  * Tokens are signed, not stored ([[SignedTokens]]): they survive deploys. GitHub tokens are
  * still accepted as bearer tokens, for clients configured with a header.
  */
final class McpOAuth(
  baseUrl: String,
  tokens: SignedTokens,
  clients: ClientResolver,
  github: GitHubLogin,
  usedCodes: Ref[Map[String, Long]],
):
  import McpOAuth.*

  val issuer: String = baseUrl.stripSuffix("/")
  val resource: String = s"$issuer/mcp"
  // GitHub sends people back to the OAuth app's one registered callback, `/callback`, exactly:
  // GitHub refused `/callback/mcp` even though its docs allow sub-paths. `/callback` hands MCP
  // sign-ins (state starting `osp_`) on to `/callback/mcp`; see [[McpOAuth.forwardGitHubCallback]].
  private val githubCallback = s"$issuer/callback"

  val metadata: Json.Obj = Json.Obj(
    "issuer"                                        -> Json.Str(issuer),
    "authorization_endpoint"                        -> Json.Str(s"$issuer/oauth/authorize"),
    "token_endpoint"                                -> Json.Str(s"$issuer/oauth/token"),
    "registration_endpoint"                         -> Json.Str(s"$issuer/oauth/register"),
    "response_types_supported"                      -> Json.Arr(Json.Str("code")),
    "grant_types_supported"                         -> Json.Arr(Json.Str("authorization_code"), Json.Str("refresh_token")),
    "code_challenge_methods_supported"              -> Json.Arr(Json.Str("S256")),
    "token_endpoint_auth_methods_supported"         -> Json.Arr(Json.Str("none")),
    "client_id_metadata_document_supported"         -> Json.Bool(true),
    "authorization_response_iss_parameter_supported" -> Json.Bool(true),
  )

  /** For the MCP routes: our access tokens, or a GitHub token, from an approved user or an admin. */
  val auth: McpAuth[Env] =
    McpAuth(AuthorizationServer(issuer), TokenVerifier.fromFunction[Env](verify))
      .withResourceUri(ResourceUri.unsafe(resource))

  /** The login a bearer token speaks for, without checking it again (the auth already has). */
  def loginOf(token: String): URIO[GitHubTokenResolver, Option[String]] =
    if token.startsWith(Purpose.Access.prefix) then ZIO.succeed(tokens.verify[AccessGrant](Purpose.Access, token).toOption.map(_.login))
    else ZIO.serviceWithZIO[GitHubTokenResolver](_.loginFor(token)).option

  private def verify(raw: String): ZIO[Env, AuthError, Principal] =
    for
      now   <- Clock.instant
      found <- identify(raw, now)
      (login, clientId, audience, expiresAt) = found
      _     <- isAllowed(login).filterOrFail(identity)(AuthError.Invalid(s"$login isn't approved for OpenSpaces yet"))
    yield Principal(Some(login), clientId, Set.empty, Set(audience), Some(issuer), expiresAt, raw, Json.Obj())

  /** Our access token, or else a GitHub token: (login, client, audience, expiry). */
  private def identify(raw: String, now: Instant): ZIO[Env, AuthError, (String, Option[String], String, Option[Instant])] =
    if raw.startsWith(Purpose.Access.prefix) then
      ZIO
        .fromEither(tokens.verify[AccessGrant](Purpose.Access, raw))
        .orElseFail(AuthError.Invalid("unrecognized access token"))
        .filterOrFail(_.expiresAt > now.getEpochSecond)(AuthError.Expired)
        .map(g => (g.login, Some(g.clientId), g.resource, Some(Instant.ofEpochSecond(g.expiresAt))))
    else
      ZIO
        .serviceWithZIO[GitHubTokenResolver](_.loginFor(raw))
        .orElseFail(AuthError.Invalid("unrecognized token"))
        .map(login => (login, None, resource, None))

  val routes: Routes[Env, Nothing] =
    Routes(
      Method.GET / ".well-known" / "oauth-authorization-server" -> handler(cors(Response.json(metadata.toJson))),
      Method.OPTIONS / ".well-known" / "oauth-authorization-server" -> handler(cors(Response.ok)),
      Method.POST / "oauth" / "register" -> handler((req: Request) => register(req)),
      Method.OPTIONS / "oauth" / "register" -> handler(cors(Response.ok)),
      Method.GET / "oauth" / "authorize" -> handler((req: Request) => authorize(req)),
      Method.POST / "oauth" / "authorize" -> handler((req: Request) => decide(req)),
      Method.GET / "callback" / "mcp" -> handler((req: Request) => githubCallback(req)),
      Method.POST / "oauth" / "token" -> handler((req: Request) => token(req)),
      Method.OPTIONS / "oauth" / "token" -> handler(cors(Response.ok)),
    )

  // ---- Registration (RFC 7591) ----

  private def register(req: Request): UIO[Response] =
    req.body.asString.orElseSucceed("").map: body =>
      body.fromJson[Json.Obj].left.map(_ => "the body must be a JSON object").flatMap(clients.register) match
        case Left(message) => cors(jsonError(Status.BadRequest, "invalid_client_metadata", message))
        case Right((clientId, registered)) =>
          cors(
            Response.json(Json.Obj(
              "client_id"                  -> Json.Str(clientId),
              "client_name"                -> registered.clientName.fold[Json](Json.Null)(Json.Str(_)),
              "redirect_uris"              -> Json.Arr(Chunk.fromIterable(registered.redirectUris).map(Json.Str(_))),
              "token_endpoint_auth_method" -> Json.Str("none"),
              "grant_types"                -> Json.Arr(Json.Str("authorization_code"), Json.Str("refresh_token")),
              "response_types"             -> Json.Arr(Json.Str("code")),
            ).toJson).status(Status.Created),
          )

  // ---- Authorization: consent, then GitHub ----

  private def authorize(req: Request): URIO[Env, Response] =
    val q = (name: String) => req.url.queryParams.queryParam(name).map(_.trim).filter(_.nonEmpty)
    (q("client_id"), q("redirect_uri")) match
      case (Some(clientId), Some(redirectUri)) =>
        clients.resolve(clientId).either.flatMap {
          // Without a trusted client and redirect URI, never redirect: show the error instead.
          case Left(message) =>
            ZIO.logAnnotate(LogAnnotation("stage", "resolve_client"), LogAnnotation("client_id", clientId), LogAnnotation("reason", message))(
              ZIO.logWarning("MCP sign-in refused: client not recognized"),
            ).as(page(Status.BadRequest, "Can't sign in", s"This app isn't recognized: $message."))
          case Right(client) if !client.redirectUris.contains(redirectUri) =>
            ZIO.logAnnotate(
              LogAnnotation("stage", "check_redirect"), LogAnnotation("client_id", clientId),
              LogAnnotation("redirect_uri", redirectUri), LogAnnotation("registered", client.redirectUris.mkString(" ")),
            )(ZIO.logWarning("MCP sign-in refused: redirect URI not registered"))
              .as(page(Status.BadRequest, "Can't sign in", "This app asked to return to an address it didn't register."))
          case Right(client) =>
            val back = redirectWith(redirectUri, q("state")) _
            if !q("response_type").contains("code") then ZIO.succeed(back("unsupported_response_type", "only the code flow is supported"))
            else if !q("code_challenge_method").contains("S256") || q("code_challenge").isEmpty then
              ZIO.succeed(back("invalid_request", "PKCE with S256 is required"))
            else if q("resource").exists(r => !ResourceUri.unsafe(resource).matchesAudience(r)) then
              ZIO.succeed(back("invalid_target", s"this server only issues tokens for $resource"))
            else
              Clock.instant.map: now =>
                val pending = PendingAuthorization(
                  client.clientId, client.name, redirectUri, q("code_challenge").get, resource, q("scope"), q("state"),
                  now.getEpochSecond + 600, SignedTokens.randomNonce(),
                )
                consent(tokens.sign(Purpose.Pending, pending), client, redirectUri)
                  .addCookie(Cookie.Response(
                    ConsentCookie, pending.browserNonce,
                    path = Some(Path.root / "oauth"), maxAge = Some(java.time.Duration.ofMinutes(10)),
                    isSecure = issuer.startsWith("https://"), isHttpOnly = true, sameSite = Some(Cookie.SameSite.Strict),
                  ))
        }
      case _ => ZIO.succeed(page(Status.BadRequest, "Can't sign in", "The sign-in request is missing its client or return address."))

  private def decide(req: Request): URIO[Env, Response] =
    req.body.asURLEncodedForm.orElseSucceed(Form.empty).flatMap: form =>
      val field = (name: String) => form.get(name).flatMap(_.stringValue)
      field("request").map(tokens.verify[PendingAuthorization](Purpose.Pending, _)) match
        case Some(Right(pending)) =>
          Clock.instant.map: now =>
            if pending.expiresAt < now.getEpochSecond then
              page(Status.BadRequest, "Sign-in expired", "That sign-in took too long. Start again from your app.")
            else if !req.cookie(ConsentCookie).map(_.content).contains(pending.browserNonce) then
              // Not the browser that was shown the consent page.
              page(Status.BadRequest, "Can't sign in", "Start the sign-in again from your app, in this browser.")
            else if !field("decision").contains("approve") then
              redirectWith(pending.redirectUri, pending.state)("access_denied", "you declined")
            else
              // The signed request rides through GitHub as `state`.
              seeOther(URL.decode(github.authorizeUrl(field("request").get, githubCallback)).toOption.get)
        case _ => ZIO.succeed(page(Status.BadRequest, "Can't sign in", "That sign-in request isn't valid. Start again from your app."))

  private def githubCallback(req: Request): URIO[Env, Response] =
    val q = (name: String) => req.url.queryParams.queryParam(name)
    q("state").map(tokens.verify[PendingAuthorization](Purpose.Pending, _)) match
      case Some(Right(pending)) =>
        val back = redirectWith(pending.redirectUri, pending.state) _
        val result =
          for
            now     <- Clock.instant
            _       <- ZIO.fail("expired").when(pending.expiresAt < now.getEpochSecond)
            code    <- ZIO.fromOption(q("code")).orElseFail("GitHub didn't sign you in")
            login   <- github.exchange(code, githubCallback).tapError(e =>
                         ZIO.logAnnotate(LogAnnotation("stage", "github_exchange"), LogAnnotation("client_id", pending.clientId), LogAnnotation("reason", String.valueOf(e.getMessage)))(
                           ZIO.logWarning("MCP sign-in: GitHub code exchange failed"),
                         ),
                       ).orElseFail("GitHub sign-in failed")
            allowed <- isAllowed(login)
            _       <- ZIO.fail(s"$login isn't approved for OpenSpaces yet. Sign in to the app to request access.").unless(allowed)
          yield tokens.sign(
            Purpose.Code,
            AuthorizationCode(login, pending.clientId, pending.redirectUri, pending.codeChallenge, pending.resource,
              pending.scope, now.getEpochSecond + 60, SignedTokens.randomNonce()),
          )
        result.foldZIO(
          message => ZIO.logAnnotate(LogAnnotation("stage", "github_callback"), LogAnnotation("client_id", pending.clientId), LogAnnotation("reason", message))(
            ZIO.logWarning("MCP sign-in denied"),
          ).as(back("access_denied", message)),
          code => ZIO.logInfo(s"MCP sign-in approved for ${pending.clientName}").as(
            seeOther(appendQuery(pending.redirectUri, ("code" -> code) :: pending.state.map("state" -> _).toList ++ List("iss" -> issuer))),
          ),
        )
      case other =>
        ZIO.logAnnotate(LogAnnotation("stage", "github_callback"), LogAnnotation("reason", other.fold("no state")(_.fold(e => s"bad state: $e", _ => ""))))(
          ZIO.logWarning("MCP sign-in: callback with an invalid state"),
        ).as(page(Status.BadRequest, "Can't sign in", "That sign-in request isn't valid. Start again from your app."))

  // ---- Token endpoint ----

  private def token(req: Request): URIO[Env, Response] =
    req.body.asURLEncodedForm.orElseSucceed(Form.empty).flatMap: form =>
      val field = (name: String) => form.get(name).flatMap(_.stringValue)
      val issued = field("grant_type") match
        case Some("authorization_code") => exchangeCode(field)
        case Some("refresh_token")      => refresh(field)
        case _                          => ZIO.fail(("unsupported_grant_type", "use authorization_code or refresh_token"))
      issued.fold({ case (error, description) => cors(jsonError(Status.BadRequest, error, description)) }, json =>
        cors(Response.json(json.toJson).addHeader(Header.CacheControl.NoStore)))

  private def exchangeCode(field: String => Option[String]): ZIO[Env, (String, String), Json.Obj] =
    for
      now     <- Clock.instant
      raw     <- ZIO.fromOption(field("code")).orElseFail(("invalid_request", "code is required"))
      code    <- ZIO.fromEither(tokens.verify[AuthorizationCode](Purpose.Code, raw)).orElseFail(("invalid_grant", "unknown code"))
      _       <- ZIO.fail(("invalid_grant", "the code expired")).when(code.expiresAt < now.getEpochSecond)
      _       <- ZIO.fail(("invalid_grant", "the code was issued to another client")).when(!field("client_id").contains(code.clientId))
      _       <- ZIO.fail(("invalid_grant", "redirect_uri doesn't match")).when(!field("redirect_uri").contains(code.redirectUri))
      _       <- ZIO.fail(("invalid_grant", "code_verifier doesn't match"))
                   .when(!field("code_verifier").exists(SignedTokens.pkceMatches(_, code.codeChallenge)))
      _       <- ZIO.fail(("invalid_target", "resource doesn't match the code"))
                   .when(field("resource").exists(r => !ResourceUri.unsafe(code.resource).matchesAudience(r)))
      fresh   <- usedCodes.modify { used =>
                   val live = used.filter(_._2 >= now.getEpochSecond)
                   (!live.contains(code.nonce), live + (code.nonce -> code.expiresAt))
                 }
      _       <- ZIO.fail(("invalid_grant", "the code was already used")).unless(fresh)
    yield issue(code.login, code.clientId, code.resource, code.scope, now)

  private def refresh(field: String => Option[String]): ZIO[Env, (String, String), Json.Obj] =
    for
      now     <- Clock.instant
      raw     <- ZIO.fromOption(field("refresh_token")).orElseFail(("invalid_request", "refresh_token is required"))
      grant   <- ZIO.fromEither(tokens.verify[RefreshGrant](Purpose.Refresh, raw)).orElseFail(("invalid_grant", "unknown refresh token"))
      _       <- ZIO.fail(("invalid_grant", "the refresh token expired")).when(grant.expiresAt < now.getEpochSecond)
      _       <- ZIO.fail(("invalid_grant", "the refresh token was issued to another client")).when(!field("client_id").contains(grant.clientId))
      allowed <- isAllowed(grant.login)
      _       <- ZIO.fail(("invalid_grant", "access was revoked")).unless(allowed)
    yield issue(grant.login, grant.clientId, grant.resource, grant.scope, now)

  private def issue(login: String, clientId: String, audience: String, scope: Option[String], now: Instant): Json.Obj =
    val access = tokens.sign(Purpose.Access, AccessGrant(login, clientId, audience, scope, now.getEpochSecond + AccessTtl))
    val refresh = tokens.sign(Purpose.Refresh, RefreshGrant(login, clientId, audience, scope, now.getEpochSecond + RefreshTtl))
    Json.Obj(
      Chunk(
        Some("access_token" -> Json.Str(access)),
        Some("token_type" -> Json.Str("Bearer")),
        Some("expires_in" -> Json.Num(AccessTtl)),
        Some("refresh_token" -> Json.Str(refresh)),
        scope.map(s => "scope" -> Json.Str(s)),
      ).flatten*,
    )

  // ---- Responses ----

  /** 303, never zio-http's default 307: a 307 makes the browser repeat a POST (our consent form)
    * at the new address, and GitHub answers an unexpected POST to /login/oauth/authorize with
    * its "What‽" page. 303 always continues with a GET.
    */
  private def seeOther(location: URL): Response =
    Response(Status.SeeOther, Headers(Header.Location(location)))

  private def redirectWith(redirectUri: String, state: Option[String])(error: String, description: String): Response =
    seeOther(appendQuery(redirectUri, List("error" -> error, "error_description" -> description) ++ state.map("state" -> _) ++ List("iss" -> issuer)))

  private def consent(request: String, client: KnownClient, redirectUri: String): Response =
    val host = scala.util.Try(java.net.URI(redirectUri).getHost).toOption.flatMap(Option(_)).getOrElse(redirectUri)
    page(
      Status.Ok,
      "Sign in to OpenSpaces",
      s"""<p><strong>${escape(client.name)}</strong> wants to read the OpenSpaces schedule as you.</p>
         |<p class="small">It will return to <code>${escape(host)}</code>. Next, GitHub confirms who you are.</p>
         |<form method="post" action="/oauth/authorize">
         |  <input type="hidden" name="request" value="${escape(request)}">
         |  <button type="submit" name="decision" value="approve">Continue with GitHub</button>
         |  <button type="submit" name="decision" value="deny" class="secondary">Cancel</button>
         |</form>""".stripMargin,
      raw = true,
    )

object McpOAuth:
  type Env = GitHubTokenResolver & UserRepository & AdminConfig

  /** For the app's `GET /callback`: GitHub's return from an MCP sign-in (its state is a signed
    * pending authorization, `osp_...`) goes on to `/callback/mcp` with the same query.
    */
  def forwardGitHubCallback(req: Request): Option[Response] =
    req.url.queryParams.queryParam("state").filter(_.startsWith(Purpose.Pending.prefix)).map: _ =>
      Response(Status.SeeOther, Headers(Header.Location(URL(Path.root / "callback" / "mcp", queryParams = req.url.queryParams))))

  val AccessTtl: Long = 3600
  private val ConsentCookie = "mcp_consent"

  val RefreshTtl: Long = 30L * 24 * 3600

  def isAllowed(login: String): URIO[UserRepository & AdminConfig, Boolean] =
    ZIO.serviceWith[AdminConfig](_.isAdmin(login)).flatMap: admin =>
      if admin then ZIO.succeed(true) else ZIO.serviceWithZIO[UserRepository](_.isApproved(login)).orElseSucceed(false)

  def make(baseUrl: String, key: Array[Byte], github: GitHubLogin, client: Client, allowLoopbackMetadata: Boolean = false): UIO[McpOAuth] =
    val tokens = SignedTokens(key)
    for
      clients <- ClientResolver.make(tokens, client, allowLoopbackMetadata)
      used    <- Ref.make(Map.empty[String, Long])
    yield McpOAuth(baseUrl, tokens, clients, github, used)

  /** The signing key: `MCP_TOKEN_SECRET` (at least 32 characters). Without it, a random key, so
    * every restart signs everyone out of their MCP clients.
    */
  val signingKey: UIO[Array[Byte]] =
    zio.System.env("MCP_TOKEN_SECRET").orElseSucceed(None).flatMap {
      case Some(secret) if secret.trim.length >= 32 => ZIO.succeed(secret.trim.getBytes("UTF-8"))
      case other =>
        ZIO.logWarning(
          (if other.isDefined then "MCP_TOKEN_SECRET is shorter than 32 characters" else "MCP_TOKEN_SECRET is not set") +
            ": using a random key, so MCP sign-ins end at every restart",
        ) *> ZIO.succeed { val b = new Array[Byte](32); java.security.SecureRandom().nextBytes(b); b }
    }

  def layer(baseUrl: String): ZLayer[GitHubLogin & Client, Nothing, McpOAuth] =
    ZLayer.fromZIO:
      for
        key    <- signingKey
        github <- ZIO.service[GitHubLogin]
        client <- ZIO.service[Client]
        oauth  <- make(baseUrl, key, github, client)
      yield oauth

  private def appendQuery(uri: String, params: List[(String, String)]): URL =
    val encoded = params.map((k, v) => s"${java.net.URLEncoder.encode(k, "UTF-8")}=${java.net.URLEncoder.encode(v, "UTF-8")}").mkString("&")
    URL.decode(uri + (if uri.contains("?") then "&" else "?") + encoded).toOption.get

  private def cors(response: Response): Response =
    response.addHeaders(Headers(
      Header.Custom("Access-Control-Allow-Origin", "*"),
      Header.Custom("Access-Control-Allow-Methods", "GET, POST, OPTIONS"),
      Header.Custom("Access-Control-Allow-Headers", "Content-Type, Authorization, MCP-Protocol-Version"),
    ))

  private def jsonError(status: Status, error: String, description: String): Response =
    Response.json(Json.Obj("error" -> Json.Str(error), "error_description" -> Json.Str(description)).toJson).status(status)

  def escape(s: String): String =
    s.flatMap {
      case '<'  => "&lt;"
      case '>'  => "&gt;"
      case '&'  => "&amp;"
      case '"'  => "&quot;"
      case '\'' => "&#39;"
      case c    => c.toString
    }

  /** A small self-contained page (consent and errors). It refuses to be framed (clickjacking). */
  private def page(status: Status, title: String, body: String, raw: Boolean = false): Response =
    val content = if raw then body else s"<p>${escape(body)}</p>"
    Response(
      status,
      Headers(Header.ContentType(MediaType.text.html, charset = Some(java.nio.charset.StandardCharsets.UTF_8))),
      Body.fromString(
        s"""<!doctype html><html lang="en"><head><meta charset="utf-8">
           |<meta name="viewport" content="width=device-width, initial-scale=1"><title>${escape(title)}</title>
           |<style>
           |body{font-family:system-ui,-apple-system,sans-serif;max-width:28rem;margin:3rem auto;padding:0 1rem;color:#1f2933;background:#f5f7fa}
           |h1{font-size:1.4rem}.small{color:#52606d;font-size:.9rem}
           |button{display:block;width:100%;padding:.8rem;margin:.6rem 0;border-radius:.5rem;border:0;font-size:1rem;background:#2563eb;color:#fff}
           |button.secondary{background:#e4e7eb;color:#1f2933}
           |</style></head><body><h1>${escape(title)}</h1>$content</body></html>""".stripMargin,
      ),
    )
      .addHeaders(Headers(
        Header.Custom("X-Frame-Options", "DENY"),
        Header.Custom("Content-Security-Policy", "frame-ancestors 'none'"),
        Header.CacheControl.NoStore,
      ))
