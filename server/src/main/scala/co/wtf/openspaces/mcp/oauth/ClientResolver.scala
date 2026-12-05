package co.wtf.openspaces.mcp.oauth

import zio.*
import zio.http.*
import zio.json.*
import zio.json.ast.Json

import java.net.{InetAddress, URI}

/** An OAuth client as the authorization server knows it. */
final case class KnownClient(clientId: String, name: String, redirectUris: List[String])

/** Who a `client_id` is. Two kinds are accepted:
  *
  *  - one this server issued through Dynamic Client Registration: a signed [[RegisteredClient]];
  *  - a Client ID Metadata Document (CIMD): an `https` URL whose JSON names the same `client_id`
  *    and its `redirect_uris`. Fetching a URL a client names is an SSRF risk, so only `https` to
  *    public addresses, with no redirects, a time limit and a size limit, is fetched.
  *
  * @param allowLoopbackMetadata tests only: also fetch `http` documents from loopback addresses
  */
final class ClientResolver(
  tokens: SignedTokens,
  client: Client,
  cache: Ref[Map[String, (KnownClient, java.time.Instant)]],
  allowLoopbackMetadata: Boolean,
):
  import ClientResolver.*

  def resolve(clientId: String): IO[String, KnownClient] =
    if clientId.startsWith(Purpose.Client.prefix) then
      ZIO.fromEither(tokens.verify[RegisteredClient](Purpose.Client, clientId))
        .mapBoth(_ => "unknown client", c => KnownClient(clientId, c.clientName.getOrElse("An MCP client"), c.redirectUris))
    else if pinned.contains(clientId) then ZIO.succeed(pinned(clientId))
    else if clientId.startsWith("https://") || clientId.startsWith("http://") then metadataDocument(clientId)
    else ZIO.fail("unknown client")

  /** RFC 7591 registration: public clients only (no secret), safe redirect URIs only. */
  def register(request: Json.Obj): Either[String, (String, RegisteredClient)] =
    val uris = request.get("redirect_uris").flatMap(_.asArray).toList.flatten.flatMap(_.asString)
    val method = request.get("token_endpoint_auth_method").flatMap(_.asString).getOrElse("none")
    for
      _ <- Either.cond(uris.nonEmpty, (), "redirect_uris is required")
      _ <- uris.find(u => !acceptableRedirect(u)).toLeft(()).left.map(u => s"unacceptable redirect URI: $u")
      _ <- Either.cond(method == "none", (), "only public clients (token_endpoint_auth_method none) are supported")
    yield
      val registered = RegisteredClient(uris, request.get("client_name").flatMap(_.asString).map(_.take(100)))
      (tokens.sign(Purpose.Client, registered), registered)

  private def metadataDocument(url: String): IO[String, KnownClient] =
    for
      now    <- Clock.instant
      cached <- cache.get.map(_.get(url).collect { case (c, at) if at.plusSeconds(600).isAfter(now) => c })
      known  <- cached.fold(fetch(url).tap(c => cache.update(_ + (url -> (c, now)))))(ZIO.succeed(_))
    yield known

  private def fetch(url: String): IO[String, KnownClient] =
    for
      uri      <- ZIO.attempt(URI(url)).orElseFail("client_id is not a valid URL")
      host     <- ZIO.fromOption(Option(uri.getHost)).orElseFail("client_id has no host")
      loopback  = allowLoopbackMetadata && uri.getScheme == "http" && Set("127.0.0.1", "localhost").contains(host)
      _        <- ZIO.fail("client_id must be an https URL").when(uri.getScheme != "https" && !loopback)
      _        <- ZIO.fail("client_id must not carry a fragment").when(uri.getFragment != null)
      _        <- (ZIO.attemptBlocking(InetAddress.getAllByName(host).toList).orElseFail("client_id host doesn't resolve")
                    .flatMap(addresses => ZIO.fail("client_id host isn't a public address").when(addresses.exists(isPrivate))))
                    .unless(loopback)
      target   <- ZIO.fromEither(URL.decode(url)).orElseFail("client_id is not a valid URL")
      response <- ZIO.scoped(client.request(Request.get(target).addHeader(Header.Accept(MediaType.application.json))))
                    .timeoutFail("client metadata fetch timed out")(5.seconds)
                    .mapError {
                      case message: String => message
                      case other           => s"client metadata fetch failed: $other"
                    }
      _        <- ZIO.fail {
                    val challenged = response.rawHeader("cf-mitigated").isDefined
                    s"client metadata returned ${response.status.code}" +
                      (if challenged then " (Cloudflare challenged this server's network; pin the client in ClientResolver.pinned)" else "")
                  }.when(response.status != Status.Ok)
      body     <- response.body.asString.orElseFail("client metadata unreadable")
      _        <- ZIO.fail("client metadata too large").when(body.length > 64 * 1024)
      doc      <- ZIO.fromEither(body.fromJson[Json.Obj]).orElseFail("client metadata isn't a JSON object")
      _        <- ZIO.fail("client metadata names a different client_id")
                    .when(!doc.get("client_id").flatMap(_.asString).contains(url))
      uris      = doc.get("redirect_uris").flatMap(_.asArray).toList.flatten.flatMap(_.asString)
      _        <- ZIO.fail("client metadata has no redirect_uris").when(uris.isEmpty)
    yield KnownClient(url, doc.get("client_name").flatMap(_.asString).map(_.take(100)).getOrElse(host), uris)

object ClientResolver:
  /** Metadata documents copied from their publishers, used instead of fetching. claude.ai serves
    * its document behind a Cloudflare challenge that refuses datacenter networks (Fly included),
    * so it can't be fetched from production. Pinning is safe: the redirect URIs stay on the
    * publisher's own domain. Refresh from the URL if a client changes its callback.
    */
  val pinned: Map[String, KnownClient] = List(
    KnownClient(
      "https://claude.ai/oauth/mcp-oauth-client-metadata",
      "Claude",
      List("https://claude.ai/api/mcp/auth_callback"),
    ),
  ).map(c => c.clientId -> c).toMap

  def make(tokens: SignedTokens, client: Client, allowLoopbackMetadata: Boolean = false): UIO[ClientResolver] =
    Ref.make(Map.empty[String, (KnownClient, java.time.Instant)]).map(ClientResolver(tokens, client, _, allowLoopbackMetadata))

  /** `https`, or `http` on a loopback host for native apps (RFC 8252); never a fragment. */
  def acceptableRedirect(uri: String): Boolean =
    scala.util.Try(URI(uri)).toOption.exists: u =>
      u.getFragment == null && u.getHost != null && (
        u.getScheme == "https" ||
          (u.getScheme == "http" && Set("127.0.0.1", "localhost", "[::1]", "::1").contains(u.getHost))
      )

  private def isPrivate(address: InetAddress): Boolean =
    address.isLoopbackAddress || address.isSiteLocalAddress || address.isLinkLocalAddress ||
      address.isAnyLocalAddress || address.isMulticastAddress ||
      // IPv6 unique local (fc00::/7) and IPv4 carrier-grade NAT (100.64.0.0/10)
      (address.getAddress.length == 16 && (address.getAddress()(0) & 0xfe) == 0xfc) ||
      (address.getAddress.length == 4 && (address.getAddress()(0) & 0xff) == 100 && (address.getAddress()(1) & 0xc0) == 64)
