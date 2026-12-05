package co.wtf.openspaces

import zio.*
import zio.direct.*
import zio.http.*
import zio.http.ChannelEvent.{
  ExceptionCaught,
  Read,
  UserEvent,
  UserEventTriggered,
}
import zio.json.*

case class BackendSocketApp(
  discussionService: SessionService,
  randomActionSpawner: RandomActionSpawner):

  val socketApp: WebSocketApp[Any] =
    Handler.webSocket { channel =>
      defer:
        val openSpacesChannel = OpenSpacesServerChannel(channel)
        channel.receiveAll {
          case Read(WebSocketFrame.Text(text)) =>
            text.fromJson[WebSocketMessageFromClient] match
              case Left(error) =>
                ZIO.logAnnotate(LogAnnotation("stage", "decode_client_message"), LogAnnotation("reason", error))(
                  ZIO.logWarning("WebSocket: unreadable message from client"),
                )
              case Right(value) =>
                defer:
                  discussionService
                    .handleMessage(value,
                                   openSpacesChannel,
                    )
                    .run

          case UserEventTriggered(UserEvent.HandshakeComplete) =>
            LiveDiagnostics.global.socketOpened(channel)

          case Read(WebSocketFrame.Close(status, reason)) =>
            LiveDiagnostics.global.socketClosed(channel, s"closed by the client ($status${reason.fold("")(r => s": $r")})") *>
              discussionService.removeChannel(openSpacesChannel)

          case ExceptionCaught(cause) =>
            LiveDiagnostics.global.socketClosed(channel, s"error: ${cause.getMessage}") *>
              discussionService.removeChannel(openSpacesChannel)

          case ChannelEvent.Unregistered =>
            // Dropped without a close frame (network, tab closed, host tore the view down).
            LiveDiagnostics.global.socketClosed(channel, "connection dropped")

          case other =>
            ZIO.unit
        }.run
    }

  val socketRoutes =
    Routes(
      Method.GET / "discussions" -> handler(socketApp.toResponse),
    )

object BackendSocketApp:
  val layer =
    ZLayer.derive[BackendSocketApp]
