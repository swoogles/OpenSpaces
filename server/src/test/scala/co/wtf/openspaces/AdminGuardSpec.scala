package co.wtf.openspaces

import co.wtf.openspaces.auth.{AdminConfig, AdminGuard}
import co.wtf.openspaces.github.GitHubTokenResolver
import zio.*
import zio.http.*
import zio.test.*

/** Admin endpoints trust a verified GitHub token, never a username the caller supplies. */
object AdminGuardSpec extends ZIOSpecDefault:

  // A real admin endpoint (the shared definition the web client calls), plus probes.
  private val routes = AdminGuard(
    Routes(
      RandomActionApi.runScheduling.implement(_ => ZIO.succeed(ScheduleResult(0, 0, 0, 0))),
      Method.GET / "api" / "auth" / "status" -> handler(AdminGuard.caller.get.map(who => Response.text(who.getOrElse("anonymous")))),
      Method.GET / "elsewhere" -> handler(Response.text("open")),
    ),
  )

  private def call(method: Method, path: String, token: Option[String]) =
    val request = Request(method = method, url = URL.decode(path).toOption.get)
    routes.runZIO(token.fold(request)(t => request.addHeader(Header.Authorization.Bearer(t))))

  override def spec = suite("AdminGuard")(
    test("admin endpoints: 401 with no token, even claiming to be an admin; 403 for a non-admin; OK for an admin") {
      for
        none    <- call(Method.POST, "/api/admin/schedule?adminUsername=boss", None)
        bogus   <- call(Method.POST, "/api/admin/schedule", Some("not-a-token"))
        alice   <- call(Method.POST, "/api/admin/schedule?adminUsername=boss", Some("test_token_alice"))
        boss    <- call(Method.POST, "/api/admin/schedule", Some("test_token_boss"))
      yield assertTrue(
        none.status == Status.Unauthorized,
        bogus.status == Status.Unauthorized,
        alice.status == Status.Forbidden,
        boss.status == Status.Ok,
      )
    },
    test("auth status sees the verified caller, not the query") {
      for
        anonymous <- call(Method.GET, "/api/auth/status?username=boss", None).flatMap(_.body.asString)
        verified  <- call(Method.GET, "/api/auth/status?username=boss", Some("test_token_alice")).flatMap(_.body.asString)
      yield assertTrue(anonymous == "anonymous", verified == "alice")
    },
    test("other routes are untouched") {
      for response <- call(Method.GET, "/elsewhere", None)
      yield assertTrue(response.status == Status.Ok)
    },
  ).provide(
    GitHubTokenResolver.testLayer,
    ZLayer.succeed(AdminConfig(Set("boss"), "access-requests")),
    Scope.default,
  )
