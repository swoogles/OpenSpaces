package co.wtf.openspaces.mcp.oauth

import co.wtf.openspaces.github.GitHubTokenResolver
import zio.*
import zio.http.*
import zio.json.*

/** Who signs in: GitHub's OAuth login, through the app's existing OAuth app. Only the user's
  * login is kept; the GitHub token is used once and dropped.
  */
trait GitHubLogin:
  def authorizeUrl(state: String, redirectUri: String): String
  def exchange(code: String, redirectUri: String): Task[String]

object GitHubLogin:
  private case class TokenResponse(access_token: Option[String], error: Option[String]) derives JsonDecoder

  final class Live(clientId: String, clientSecret: String, client: Client, resolver: GitHubTokenResolver) extends GitHubLogin:
    private def encode(s: String) = java.net.URLEncoder.encode(s, "UTF-8")

    def authorizeUrl(state: String, redirectUri: String): String =
      s"https://github.com/login/oauth/authorize?client_id=${encode(clientId)}&redirect_uri=${encode(redirectUri)}&state=${encode(state)}"

    def exchange(code: String, redirectUri: String): Task[String] =
      for
        url      <- ZIO.fromEither(URL.decode("https://github.com/login/oauth/access_token"))
        response <- ZIO.scoped(
                      client.request(
                        Request
                          .post(url, Body.fromURLEncodedForm(Form(
                            FormField.simpleField("client_id", clientId),
                            FormField.simpleField("client_secret", clientSecret),
                            FormField.simpleField("code", code),
                            FormField.simpleField("redirect_uri", redirectUri),
                          )))
                          .addHeader(Header.Accept(MediaType.application.json)),
                      ).flatMap(_.body.asString),
                    )
        token    <- ZIO.fromEither(response.fromJson[TokenResponse]).mapError(e => Exception(s"GitHub token response: $e"))
        access   <- ZIO.fromOption(token.access_token).orElseFail(Exception(s"GitHub refused the code: ${token.error.getOrElse("no reason")}"))
        login    <- resolver.loginFor(access)
      yield login

  val live: ZLayer[Client & GitHubTokenResolver, Throwable, GitHubLogin] =
    ZLayer.fromZIO:
      for
        id       <- co.wtf.openspaces.ConfigCheck.env("GITHUB_CLIENT_ID").someOrFail(Exception("GITHUB_CLIENT_ID is not set"))
        secret   <- co.wtf.openspaces.ConfigCheck.env("GITHUB_CLIENT_SECRET").someOrFail(Exception("GITHUB_CLIENT_SECRET is not set"))
        client   <- ZIO.service[Client]
        resolver <- ZIO.service[GitHubTokenResolver]
      yield Live(id, secret, client, resolver)

  /** Tests: GitHub "approves" at once, as `login`, by sending the browser straight back. */
  def test(login: String): GitHubLogin = new GitHubLogin:
    private def encode(s: String) = java.net.URLEncoder.encode(s, "UTF-8")
    def authorizeUrl(state: String, redirectUri: String): String =
      s"$redirectUri?code=${encode("gh-" + login)}&state=${encode(state)}"
    def exchange(code: String, redirectUri: String): Task[String] =
      ZIO.succeed(code.stripPrefix("gh-"))
