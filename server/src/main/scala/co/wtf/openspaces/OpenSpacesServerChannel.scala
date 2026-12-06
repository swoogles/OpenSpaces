package co.wtf.openspaces

import zio.*
import zio.http.*
import zio.json.*

case class OpenSpacesServerChannel(
  channel: WebSocketChannel):
  def send(
    message: WebSocketMessageFromServer,
  ): ZIO[Any, Throwable, Unit] =
    channel.send(
      ChannelEvent.Read(WebSocketFrame.text(message.toJson)),
    ) *> LiveDiagnostics.global.sent(channel, OpenSpacesServerChannel.isChange(message))

object OpenSpacesServerChannel:
  import WebSocketMessageFromServer.*

  /** A confirmed action that changes what a view shows: not a keep-alive, Slack counts, a location,
    * or a whole-state replacement (sent on connect and on reloads).
    */
  def isChange(message: WebSocketMessageFromServer): Boolean =
    val event: Option[Product] = message match
      case DiscussionActionConfirmedMessage(e)       => Some(e)
      case ActivityActionConfirmedMessage(e)         => Some(e)
      case LightningTalkActionConfirmedMessage(e)    => Some(e)
      case HackathonProjectActionConfirmedMessage(e) => Some(e)
      case _                                         => None
    event.exists(e => !Set("StateReplace", "Rejected", "Unauthorized").contains(e.productPrefix))
