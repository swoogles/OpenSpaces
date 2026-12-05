package co.wtf.openspaces.agentview

import org.scalajs.dom
import zio.json.*
import zio.json.ast.Json

import scala.collection.mutable
import scala.concurrent.{Future, Promise}
import scala.scalajs.js

/** The view's side of MCP Apps: JSON-RPC 2.0 over `postMessage` with the host window
  * (https://github.com/modelcontextprotocol/ext-apps, spec 2026-01-26).
  *
  * Messages are converted to and from `zio.json` ASTs at the boundary, so everything past
  * this class is typed.
  */
final class HostBridge(host: dom.Window):
  private var nextId = 1
  private val pending = mutable.Map.empty[Int, Promise[Json]]
  private val listeners = mutable.Map.empty[String, List[Json => Unit]]

  dom.window.addEventListener("message", (event: dom.MessageEvent) => receive(event))

  /** Send a request and complete with its `result`, or fail with its `error`. */
  def request(method: String, params: Json.Obj): Future[Json] =
    val id = nextId
    nextId += 1
    val promise = Promise[Json]()
    pending(id) = promise
    send(Json.Obj("jsonrpc" -> Json.Str("2.0"), "id" -> Json.Num(id), "method" -> Json.Str(method), "params" -> params))
    promise.future

  def notify(method: String, params: Json.Obj): Unit =
    send(Json.Obj("jsonrpc" -> Json.Str("2.0"), "method" -> Json.Str(method), "params" -> params))

  def onNotification(method: String)(handler: Json => Unit): Unit =
    listeners(method) = handler :: listeners.getOrElse(method, Nil)

  private def send(message: Json.Obj): Unit =
    host.postMessage(js.JSON.parse(message.toJson), "*")

  private def receive(event: dom.MessageEvent): Unit =
    // Only the host may talk to the view.
    if event.source == host then
      js.JSON.stringify(event.data.asInstanceOf[js.Any]).fromJson[Json].toOption.flatMap(_.asObject).foreach { message =>
        val method = message.get("method").flatMap(_.asString)
        val id = message.get("id").flatMap(_.asNumber).map(_.value.intValue)
        (method, id) match
          case (None, Some(responseId)) =>
            pending.remove(responseId).foreach { promise =>
              message.get("error") match
                case Some(error) =>
                  val text = error.asObject.flatMap(_.get("message")).flatMap(_.asString).getOrElse(error.toJson)
                  promise.failure(new Exception(text))
                case None => promise.success(message.get("result").getOrElse(Json.Null))
            }
          case (Some(name), None) =>
            val params = message.get("params").getOrElse(Json.Obj())
            listeners.getOrElse(name, Nil).foreach(_(params))
          case _ => () // A request from the host: this view offers none.
      }
