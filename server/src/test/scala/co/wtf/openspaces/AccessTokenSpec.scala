package co.wtf.openspaces

import zio.test.*

/** GitHub's token endpoint, asked for JSON: what a classic OAuth app gets back, and a refusal. */
object AccessTokenSpec extends ZIOSpecDefault:
  def spec = suite("AccessToken.parseJson")(
    test("a classic OAuth app's response has no refresh token") {
      val parsed = AccessToken.parseJson("""{"access_token":"gho_abc","token_type":"bearer","scope":""}""")
      assertTrue(
        parsed.map(_.accessToken) == Right("gho_abc"),
        parsed.map(_.refreshToken) == Right("Not found"),
      )
    },
    test("a GitHub App's response carries refresh details") {
      val parsed = AccessToken.parseJson(
        """{"access_token":"ghu_abc","expires_in":28800,"refresh_token":"ghr_xyz","refresh_token_expires_in":15897600,"token_type":"bearer"}""",
      )
      assertTrue(parsed.map(_.refreshToken) == Right("ghr_xyz"), parsed.map(_.expiresIn) == Right(28800))
    },
    test("a refused code reports GitHub's reason") {
      val parsed = AccessToken.parseJson(
        """{"error":"incorrect_client_credentials","error_description":"The client_id and/or client_secret passed are incorrect.","error_uri":"https://docs.github.com"}""",
      )
      assertTrue(parsed == Left("incorrect_client_credentials: The client_id and/or client_secret passed are incorrect."))
    },
  )
