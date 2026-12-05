package co.wtf.openspaces.auth

import co.wtf.openspaces.github.GitHubTokenResolver
import zio.*
import zio.http.*
import zio.json.*

/** Who is really calling, for routes that must not trust a username the caller supplies.
  *
  * - Every `/api/admin/...` request needs a GitHub token (`Authorization: Bearer <token>`, as the web
  *   app sends to `/ticket`) that resolves to a login in `ADMIN_USERS`: 401 without a usable token,
  *   403 for anyone else. Query parameters such as `adminUsername` decide nothing.
  * - `/api/auth/status` is open, but learns the verified login through [[caller]], so only an
  *   admin sees the user lists.
  */
object AdminGuard:

  /** The verified GitHub login of the current request, when it carried a valid token. */
  val caller: FiberRef[Option[String]] =
    Unsafe.unsafe(implicit unsafe => FiberRef.unsafe.make(Option.empty[String]))

  private def isAdminPath(path: String) = path == "/api/admin" || path.startsWith("/api/admin/")
  private def identifies(path: String) = isAdminPath(path) || path == "/api/auth/status"

  private def login(request: Request): URIO[GitHubTokenResolver, Option[String]] =
    request.rawHeader("authorization").map(GitHubTokenResolver.normalizeToken).filter(_.nonEmpty) match
      case Some(token) => ZIO.serviceWithZIO[GitHubTokenResolver](_.loginFor(token)).option
      case None        => ZIO.none

  private def refuse(status: Status, message: String): Response =
    Response.json(Map("success" -> false.toString, "message" -> message).toJson).status(status)

  def apply[R](routes: Routes[R, Response]): Routes[R & GitHubTokenResolver & AdminConfig, Response] =
    routes.transform: handler =>
      Handler.fromFunctionZIO[Request]: request =>
        val path = request.path.encode
        if !identifies(path) then ZIO.scoped(handler(request))
        else
          for
            who      <- login(request)
            admin    <- ZIO.serviceWith[AdminConfig](config => who.exists(config.isAdmin))
            response <-
              if isAdminPath(path) && who.isEmpty then
                ZIO.succeed(refuse(Status.Unauthorized, "Sign in as an admin: send your GitHub token as a bearer token."))
              else if isAdminPath(path) && !admin then
                ZIO.succeed(refuse(Status.Forbidden, s"${who.get} isn't an admin."))
              else ZIO.scoped(caller.locally(who)(handler(request)))
          yield response
