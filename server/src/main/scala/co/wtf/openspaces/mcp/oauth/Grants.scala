package co.wtf.openspaces.mcp.oauth

import zio.json.*

/** What the authorization server signs. Times are epoch seconds. */

/** A client registered with Dynamic Client Registration (RFC 7591): its id is this, signed. */
final case class RegisteredClient(redirectUris: List[String], clientName: Option[String]) derives JsonCodec

/** An authorization request between the consent page and GitHub's callback. */
final case class PendingAuthorization(
  clientId: String,
  clientName: String,
  redirectUri: String,
  codeChallenge: String,
  resource: String,
  scope: Option[String],
  state: Option[String],
  expiresAt: Long,
  /** Also set as a cookie on the consent page: approving requires both, so a page elsewhere
    * can't submit the approval form with a request it obtained for itself (login CSRF).
    */
  browserNonce: String,
) derives JsonCodec

final case class AuthorizationCode(
  login: String,
  clientId: String,
  redirectUri: String,
  codeChallenge: String,
  resource: String,
  scope: Option[String],
  expiresAt: Long,
  nonce: String,
) derives JsonCodec

final case class AccessGrant(login: String, clientId: String, resource: String, scope: Option[String], expiresAt: Long)
    derives JsonCodec

final case class RefreshGrant(login: String, clientId: String, resource: String, scope: Option[String], expiresAt: Long)
    derives JsonCodec
