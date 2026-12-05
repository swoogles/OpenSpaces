package co.wtf.openspaces.mcp

import com.jamesward.ziohttp.mcp.*
import zio.*

/** MCP webhook subscriptions kept in memory. The app runs on one machine; after a restart the
  * store is empty, and each client's next refresh (at most an hour later) subscribes again.
  * `durable = false` also stops the server from granting subscriptions that never expire.
  */
final class InMemoryWebhookStore(
  subscriptions: Ref[Map[McpWebhookSubscriptionId, McpWebhookSubscription]],
  verifications: Ref[Map[(McpWebhookPrincipalId, McpWebhookUrl), McpWebhookVerification]],
) extends McpWebhookStore:
  def durable: Boolean = false

  def get(id: McpWebhookSubscriptionId): IO[McpWebhookStoreError, Option[McpWebhookSubscription]] =
    subscriptions.get.map(_.get(id))

  def all: IO[McpWebhookStoreError, Chunk[McpWebhookSubscription]] =
    subscriptions.get.map(m => Chunk.fromIterable(m.values))

  def put(subscription: McpWebhookSubscription): IO[McpWebhookStoreError, Unit] =
    subscriptions.update(_.updated(subscription.id, subscription))

  def update(id: McpWebhookSubscriptionId)(f: McpWebhookSubscription => McpWebhookSubscription)
    : IO[McpWebhookStoreError, Option[McpWebhookSubscription]] =
    subscriptions.modify: m =>
      m.get(id).map(f) match
        case Some(updated) => (Some(updated), m.updated(id, updated))
        case None          => (None, m)

  def delete(id: McpWebhookSubscriptionId): IO[McpWebhookStoreError, Unit] =
    subscriptions.update(_ - id)

  def verification(principal: McpWebhookPrincipalId, url: McpWebhookUrl): IO[McpWebhookStoreError, Option[McpWebhookVerification]] =
    verifications.get.map(_.get((principal, url)))

  def putVerification(verification: McpWebhookVerification): IO[McpWebhookStoreError, Unit] =
    verifications.update(_.updated((verification.principal, verification.url), verification))

object InMemoryWebhookStore:
  val layer: ULayer[McpWebhookStore] =
    ZLayer.fromZIO:
      for
        subscriptions <- Ref.make(Map.empty[McpWebhookSubscriptionId, McpWebhookSubscription])
        verifications <- Ref.make(Map.empty[(McpWebhookPrincipalId, McpWebhookUrl), McpWebhookVerification])
      yield InMemoryWebhookStore(subscriptions, verifications)
