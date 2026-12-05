package co.wtf.openspaces

import zio.*
import zio.http.*
import zio.json.*
import zio.http.ChannelEvent.Read
import zio.http.codec.PathCodec._
import zio.http.codec._
import zio.http.endpoint._
import zio.schema._
import scala.concurrent.Future
import scala.concurrent.ExecutionContext.Implicits.global

case class ActiveStatus(active: Boolean) derives Schema, JsonCodec
case class VersionInfo(version: String) derives Schema, JsonCodec
case class ScheduleResult(
  scheduled: Int,
  moved: Int,
  unscheduled: Int,
  lockedExcluded: Int) derives Schema, JsonCodec
case class DeleteTopicsResult(deleted: Int) derives Schema, JsonCodec
case class ClearScheduleResult(cleared: Int) derives Schema, JsonCodec
case class DeleteRandomUsersResult(
  deletedUsers: Int,
  deletedConfirmedActions: Int) derives Schema, JsonCodec
case class ReloadStateResult(
  discussions: Int,
  lightningTalks: Int,
  hackathonProjects: Int,
  activities: Int) derives Schema, JsonCodec
case class RefreshStatus(status: String) derives Schema, JsonCodec

// Authorization status response
case class AuthStatusResponse(
  username: String,
  approved: Boolean,
  isAdmin: Boolean,
  slackLinked: Boolean = false,
  pendingUsers: Option[List[PendingUserInfo]] = None,
  approvedUsers: Option[List[ApprovedUserInfo]] = None,
) derives Schema, JsonCodec

case class PendingUserInfo(
  username: String,
  displayName: Option[String],
  requestedAt: String,
) derives Schema, JsonCodec

case class ApprovedUserInfo(
  username: String,
  displayName: Option[String],
) derives Schema, JsonCodec

case class ApproveUserRequest(username: String) derives Schema, JsonCodec
case class RevokeUserRequest(username: String) derives Schema, JsonCodec
case class UserActionResult(success: Boolean, message: String) derives Schema, JsonCodec

case class AdminTopicInfo(
  id: Long,
  topic: String,
  facilitator: String,
  votes: Int,
) derives Schema, JsonCodec

case class AdminTopicsResponse(
  topics: List[AdminTopicInfo],
) derives Schema, JsonCodec

// Confirmed action log entry for visualization/replay
case class ConfirmedActionEntry(
  id: Long,
  createdAtEpochMs: Long,
  entityType: String,
  actionType: String,
  payload: String,  // JSON string
  actor: Option[String],  // GitHub username
) derives Schema, JsonCodec

case class ConfirmedActionsResponse(
  actions: List[ConfirmedActionEntry],
) derives Schema, JsonCodec

object RandomActionApi {
  val ticketGet =
    Endpoint(RoutePattern.GET / "ticket")
      .header[String]("Authorization")
      .out[Ticket]

  val refreshGet =
    Endpoint(RoutePattern.GET / "refresh")
      .header(HeaderCodec.cookie.optional)
      .out[RefreshStatus]
      .outHeader(HeaderCodec.setCookie)
      .outHeader(HeaderCodec.setCookie)
      .outHeader(HeaderCodec.setCookie)
      .outHeader(HeaderCodec.setCookie)

  val versionGet =
    Endpoint(RoutePattern.GET / "api" / "version")
      .out[VersionInfo]
  
  val randomActionGet =
    Endpoint(RoutePattern.GET / "api" / "admin" / "random-actions")
    //  PathCodec.int("id")
    .out[ActiveStatus]
  
  val randomActionToggle =
    Endpoint(RoutePattern.POST / "api" / "admin" / "random-actions" / "toggle")
      .in[Unit]
      .out[ActiveStatus]
  
  val randomScheduleGet =
    Endpoint(RoutePattern.GET / "api" / "admin" / "schedule-chaos")
    .out[ActiveStatus]
  
  val randomScheduleToggle =
    Endpoint(RoutePattern.POST / "api" / "admin" / "schedule-chaos" / "toggle")
      .out[ActiveStatus]

  val deleteAllTopics =
    Endpoint(RoutePattern.POST / "api" / "admin" / "topics" / "delete-all")
      .out[DeleteTopicsResult]

  val deleteAllRandomUsersRecords =
    Endpoint(RoutePattern.POST / "api" / "admin" / "random-users" / "delete-all-records")
      .out[DeleteRandomUsersResult]

  val runScheduling =
    Endpoint(RoutePattern.POST / "api" / "admin" / "schedule")
      .header[String]("Authorization")
      .out[ScheduleResult]

  val clearSchedule =
    Endpoint(RoutePattern.POST / "api" / "admin" / "schedule" / "clear")
      .header[String]("Authorization")
      .out[ClearScheduleResult]

  val reloadState =
    Endpoint(RoutePattern.POST / "api" / "admin" / "state" / "reload")
      .header[String]("Authorization")
      .out[ReloadStateResult]

  val hackathonChaosGet =
    Endpoint(RoutePattern.GET / "api" / "admin" / "hackathon-chaos")
      .out[ActiveStatus]

  val hackathonChaosToggle =
    Endpoint(RoutePattern.POST / "api" / "admin" / "hackathon-chaos" / "toggle")
      .out[ActiveStatus]

  val confirmedActionsGet =
    Endpoint(RoutePattern.GET / "api" / "admin" / "confirmed-actions")
      .out[ConfirmedActionsResponse]

  // Authorization endpoints
  val authStatusGet =
    Endpoint(RoutePattern.GET / "api" / "auth" / "status")
      .query[String](HttpCodec.query[String]("username"))
      .header[String]("Authorization")
      .out[AuthStatusResponse]

  val approveUserPost =
    Endpoint(RoutePattern.POST / "api" / "admin" / "users" / "approve")
      .query[String](HttpCodec.query[String]("adminUsername"))
      .header[String]("Authorization")
      .in[ApproveUserRequest]
      .out[UserActionResult]

  val revokeUserPost =
    Endpoint(RoutePattern.POST / "api" / "admin" / "users" / "revoke")
      .query[String](HttpCodec.query[String]("adminUsername"))
      .header[String]("Authorization")
      .in[RevokeUserRequest]
      .out[UserActionResult]

  val adminTopicsGet =
    Endpoint(RoutePattern.GET / "api" / "admin" / "topics")
      .query[String](HttpCodec.query[String]("adminUsername"))
      .out[AdminTopicsResponse]

  val adminDeleteTopicPost =
    Endpoint(RoutePattern.POST / "api" / "admin" / "topics" / "delete")
      .query[String](HttpCodec.query[String]("adminUsername"))
      .query[Long](HttpCodec.query[Long]("topicId"))
      .out[UserActionResult]

  // Documentation-only representation of the primary WebSocket message contract.
  val discussionsWebSocket =
    Endpoint(RoutePattern.GET / "discussions")
      .in[WebSocketMessageFromClient]
      .out[WebSocketMessageFromServer]

  val endpoints =
    List(
      ticketGet,
      refreshGet,
      versionGet,
      randomActionGet,
      randomActionToggle,
      randomScheduleGet,
      randomScheduleToggle,
      hackathonChaosGet,
      hackathonChaosToggle,
      deleteAllTopics,
      deleteAllRandomUsersRecords,
      runScheduling,
      clearSchedule,
      reloadState,
      confirmedActionsGet,
      authStatusGet,
      approveUserPost,
      revokeUserPost,
      adminTopicsGet,
      adminDeleteTopicPost,
      discussionsWebSocket,
    )
}

/** @param accessToken the signed-in user's GitHub token: admin calls send it, and the server
  *                    checks it (the admin endpoints trust nothing else)
  */
case class RandomActionClient(
executor: EndpointExecutor[Any, Unit, zio.Scope],
accessToken: () => String = () => "",
) {

  import zio._
  import zio.http._
  val runtime = Runtime.default
  
  def randomActionToggle: Future[ActiveStatus] = 
    futureDumb(RandomActionApi.randomActionToggle.apply(()))

  def version: Future[VersionInfo] =
    futureDumb(RandomActionApi.versionGet.apply(()))

  def randomActionStatus: Future[ActiveStatus] =
    futureDumb(RandomActionApi.randomActionGet.apply(()))

  def randomScheduleStatus: Future[ActiveStatus] =
    futureDumb(RandomActionApi.randomScheduleGet.apply(()))
  
  def ticket(accessToken: String): Future[Ticket] =
    futureDumb(
      RandomActionApi.ticketGet.apply(
        s"Bearer $accessToken",
      )
    )

  def refresh: Future[RefreshStatus] =
    futureDumb(RandomActionApi.refreshGet.apply(None)).map(_._1)

  private def futureDumb[P, I, E, O, A <: AuthType](
  invocation: Invocation[P, I, ZNothing, O, zio.http.endpoint.AuthType.None.type]
  ) = {
  
  Unsafe.unsafe { implicit unsafe =>
    runtime.unsafe.runToFuture(
      ZIO.scoped(
        executor(invocation)
        )
      )
  }
  }
    
  private def bearer: String = s"Bearer ${accessToken()}"

  def  randomScheduleActionToggle: Future[ActiveStatus] = {
    futureDumb(RandomActionApi.randomScheduleToggle.apply(()))
  }

  def deleteAllTopics: Future[DeleteTopicsResult] =
    futureDumb(RandomActionApi.deleteAllTopics.apply(()))

  def deleteAllRandomUsersRecords: Future[DeleteRandomUsersResult] =
    futureDumb(RandomActionApi.deleteAllRandomUsersRecords.apply(()))

  def runScheduling: Future[ScheduleResult] =
    futureDumb(RandomActionApi.runScheduling.apply(bearer))

  def clearSchedule: Future[ClearScheduleResult] =
    futureDumb(RandomActionApi.clearSchedule.apply(bearer))

  def reloadState: Future[ReloadStateResult] =
    futureDumb(RandomActionApi.reloadState.apply(bearer))

  def hackathonChaosStatus: Future[ActiveStatus] =
    futureDumb(RandomActionApi.hackathonChaosGet.apply(()))

  def hackathonChaosToggle: Future[ActiveStatus] =
    futureDumb(RandomActionApi.hackathonChaosToggle.apply(()))

  def authStatus(username: String): Future[AuthStatusResponse] =
    futureDumb(RandomActionApi.authStatusGet.apply((username, bearer)))

  def approveUser(adminUsername: String, username: String): Future[UserActionResult] =
    futureDumb(RandomActionApi.approveUserPost.apply((adminUsername, bearer, ApproveUserRequest(username))))

  def revokeUser(adminUsername: String, username: String): Future[UserActionResult] =
    futureDumb(RandomActionApi.revokeUserPost.apply((adminUsername, bearer, RevokeUserRequest(username))))

  def adminTopics(adminUsername: String): Future[AdminTopicsResponse] =
    futureDumb(RandomActionApi.adminTopicsGet.apply(adminUsername))

  def adminDeleteTopic(adminUsername: String, topicId: Long): Future[UserActionResult] =
    futureDumb(RandomActionApi.adminDeleteTopicPost.apply((adminUsername, topicId)))
}
