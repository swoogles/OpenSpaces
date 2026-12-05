package co.wtf.openspaces.mcp.oauth

import zio.json.*

import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import java.util.Base64
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec

/** What a signed value is for. The purpose is part of what is signed, so a value signed for one
  * purpose (an authorization code, say) never verifies as another (an access token).
  */
enum Purpose(val label: String, val prefix: String):
  case Client extends Purpose("client", "osc_")
  case Pending extends Purpose("pending", "osp_")
  case Code extends Purpose("code", "osac_")
  case Access extends Purpose("access", "osat_")
  case Refresh extends Purpose("refresh", "osrt_")

/** Compact signed values: `<prefix><base64url(json)>.<base64url(HMAC-SHA256)>`.
  *
  * They let the authorization server hand out client ids, codes and tokens without storing
  * them, so they survive a restart of the single app machine. They are signed, not encrypted:
  * nothing secret goes in them (a GitHub login, a client id, expiry times).
  */
final class SignedTokens(key: Array[Byte]):
  require(key.length >= 32, "the signing key needs at least 32 bytes")

  private val encoder = Base64.getUrlEncoder.withoutPadding
  private val decoder = Base64.getUrlDecoder

  private def mac(purpose: Purpose, payload: String): Array[Byte] =
    val hmac = Mac.getInstance("HmacSHA256")
    hmac.init(SecretKeySpec(key, "HmacSHA256"))
    hmac.doFinal(s"openspaces-v1.${purpose.label}.$payload".getBytes(UTF_8))

  def sign[A: JsonEncoder](purpose: Purpose, value: A): String =
    val payload = encoder.encodeToString(value.toJson.getBytes(UTF_8))
    s"${purpose.prefix}$payload.${encoder.encodeToString(mac(purpose, payload))}"

  def verify[A: JsonDecoder](purpose: Purpose, token: String): Either[String, A] =
    if !token.startsWith(purpose.prefix) then Left(s"not a ${purpose.label} value")
    else
      token.stripPrefix(purpose.prefix).split('.') match
        case Array(payload, signature) =>
          val expected = mac(purpose, payload)
          val provided = scala.util.Try(decoder.decode(signature)).getOrElse(Array.emptyByteArray)
          if !MessageDigest.isEqual(expected, provided) then Left(s"bad ${purpose.label} signature")
          else
            scala.util.Try(new String(decoder.decode(payload), UTF_8)).toEither.left.map(_ => "bad encoding")
              .flatMap(_.fromJson[A])
        case _ => Left(s"malformed ${purpose.label} value")

object SignedTokens:
  /** RFC 7636 S256: `BASE64URL(SHA256(ASCII(verifier)))`. */
  def pkceChallenge(verifier: String): String =
    Base64.getUrlEncoder.withoutPadding.encodeToString(MessageDigest.getInstance("SHA-256").digest(verifier.getBytes(UTF_8)))

  private val VerifierPattern = "^[A-Za-z0-9._~-]{43,128}$".r

  def pkceMatches(verifier: String, challenge: String): Boolean =
    VerifierPattern.matches(verifier) &&
      MessageDigest.isEqual(pkceChallenge(verifier).getBytes(UTF_8), challenge.getBytes(UTF_8))

  def randomNonce(): String =
    val bytes = new Array[Byte](16)
    java.security.SecureRandom().nextBytes(bytes)
    Base64.getUrlEncoder.withoutPadding.encodeToString(bytes)
