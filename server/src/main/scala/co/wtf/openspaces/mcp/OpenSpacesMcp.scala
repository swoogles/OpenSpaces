package co.wtf.openspaces.mcp

import co.wtf.openspaces.activities.ActivityService
import co.wtf.openspaces.auth.AdminConfig
import co.wtf.openspaces.db.UserRepository
import co.wtf.openspaces.discussions.{Discussion, DiscussionState, DiscussionStore, VotePosition}
import co.wtf.openspaces.github.GitHubTokenResolver
import co.wtf.openspaces.hackathon.HackathonProjectService
import co.wtf.openspaces.lightning_talks.LightningTalkService
import com.jamesward.ziohttp.mcp.*
import com.jamesward.ziohttp.mcp.auth.StaticBearer
import neotype.unwrap
import zio.*
import zio.http.*
import zio.schema.*
import zio.schema.annotation.description

/** A read-only MCP server at `/mcp`, so an assistant can answer questions about the event:
  * what topics are proposed, what's scheduled where, and which activities, lightning talks and
  * hackathon projects exist.
  *
  * Callers authenticate with a GitHub token (`Authorization: Bearer <token>`), the same kind the
  * web client uses. The token must belong to an approved user or an admin, like the WebSocket.
  * No tool changes data.
  */
object OpenSpacesMcp:

  // ---- Outputs: flat views of the shared state, shaped for an LLM rather than the UI ----

  case class TopicView(
    id: Long,
    title: String,
    facilitator: String,
    interested: Int,
    notInterested: Int,
    scheduledAt: Option[SlotView],
    lockedTimeslot: Boolean,
    slackThreadUrl: Option[String],
  ) derives Schema

  case class SlotView(day: String, start: String, end: String, room: String) derives Schema

  case class Topics(topics: List[TopicView]) derives Schema

  case class ScheduledRoom(room: String, capacity: Int, topic: Option[String], facilitator: Option[String]) derives Schema
  case class ScheduledTime(start: String, end: String, rooms: List[ScheduledRoom]) derives Schema
  case class ScheduleDay(day: String, times: List[ScheduledTime]) derives Schema
  case class Schedule(days: List[ScheduleDay]) derives Schema

  case class ActivityView(description: String, creator: String, eventTime: String, members: List[String], slackThreadUrl: Option[String])
      derives Schema
  case class Activities(activities: List[ActivityView]) derives Schema

  case class LightningTalkView(speaker: String, night: Option[String], slot: Option[Int], slackThreadUrl: Option[String]) derives Schema
  case class LightningTalks(talks: List[LightningTalkView]) derives Schema

  case class ProjectView(title: String, owner: String, members: List[String], slackThreadUrl: Option[String]) derives Schema
  case class Projects(projects: List[ProjectView]) derives Schema

  // ---- Inputs ----

  case class TopicFilter(
    @description("Only topics with a room and time (true), only unscheduled ones (false), or all (omit).")
    scheduled: Option[Boolean],
  ) derives Schema

  case class DayFilter(
    @description("ISO date, e.g. 2026-03-03. Omit for every day.")
    day: Option[String],
  ) derives Schema

  // ---- Conversions ----

  private def slotView(discussion: Discussion): Option[SlotView] =
    discussion.roomSlot.map: rs =>
      SlotView(
        rs.timeSlot.startTime.toLocalDate.toString,
        rs.timeSlot.startTime.toLocalTime.toString,
        rs.timeSlot.endTime.toLocalTime.toString,
        rs.room.name,
      )

  private def topicView(d: Discussion): TopicView =
    TopicView(
      id = d.id.unwrap,
      title = d.topic.unwrap,
      facilitator = d.facilitatorDisplayName.getOrElse(d.facilitator.unwrap),
      interested = d.interestedParties.count(_.position == VotePosition.Interested),
      notInterested = d.interestedParties.count(_.position == VotePosition.NotInterested),
      scheduledAt = slotView(d),
      lockedTimeslot = d.lockedTimeslot,
      slackThreadUrl = d.slackThreadUrl,
    )

  def topics(state: DiscussionState, scheduled: Option[Boolean]): Topics =
    Topics(
      state.data.values.toList
        .filter(d => scheduled.forall(_ == d.roomSlot.isDefined))
        .sortBy(d => (d.roomSlot.map(_.timeSlot.startTime.toString).getOrElse("~"), -d.interestedParties.size, d.id.unwrap))
        .map(topicView),
    )

  def schedule(state: DiscussionState, day: Option[String]): Schedule =
    val byRoomSlot = state.data.values.flatMap(d => d.roomSlot.map(_ -> d)).toMap
    Schedule(
      state.slots
        .filter(daySlots => day.forall(_ == daySlots.date.toString))
        .map: daySlots =>
          ScheduleDay(
            daySlots.date.toString,
            daySlots.slots.map: forAllRooms =>
              ScheduledTime(
                forAllRooms.time.startTime.toLocalTime.toString,
                forAllRooms.time.endTime.toLocalTime.toString,
                forAllRooms.rooms.map: room =>
                  val d = byRoomSlot.get(co.wtf.openspaces.RoomSlot(room, forAllRooms.time))
                  ScheduledRoom(
                    room.name,
                    room.capacity,
                    d.map(_.topic.unwrap),
                    d.map(x => x.facilitatorDisplayName.getOrElse(x.facilitator.unwrap)),
                  ),
              ),
          ),
    )

  // ---- Tools ----

  /** Every tool here only reads in-memory state. */
  private def readOnlyTool(name: String) =
    McpTool(name).annotations(readOnly = OptBool.True, destructive = OptBool.False, openWorld = OptBool.False)

  val listTopics =
    readOnlyTool("list_topics")
      .description("Open-space discussion topics with facilitator, vote counts and, if scheduled, the room and time.")
      .handle[DiscussionStore, Nothing, TopicFilter, Topics]: filter =>
        ZIO.serviceWithZIO[DiscussionStore](_.snapshot).map(topics(_, filter.scheduled))

  val getSchedule =
    readOnlyTool("get_schedule")
      .description("The open-space schedule grid: every day, time slot and room, with the topic in each room if any.")
      .handle[DiscussionStore, Nothing, DayFilter, Schedule]: filter =>
        ZIO.serviceWithZIO[DiscussionStore](_.snapshot).map(schedule(_, filter.day))

  val listActivities =
    readOnlyTool("list_activities")
      .description("Social activities people have proposed, with time, creator and who has joined.")
      .handle[ActivityService, Nothing, Activities]:
        ZIO.serviceWithZIO[ActivityService](_.snapshot).map: state =>
          Activities(
            state.activities.values.toList
              .sortBy(_.eventTime.toString)
              .map(a => ActivityView(a.descriptionText, a.creatorName, a.eventTime.toString, a.members.map(_.person.unwrap), a.slackThreadUrl)),
          )

  val listLightningTalks =
    readOnlyTool("list_lightning_talks")
      .description("Lightning talk proposals, with the night and slot for those already assigned.")
      .handle[LightningTalkService, Nothing, LightningTalks]:
        ZIO.serviceWithZIO[LightningTalkService](_.snapshot).map: state =>
          LightningTalks(
            state.proposals.values.toList
              .sortBy(p => (p.assignment.map(_.night.ordinal).getOrElse(Int.MaxValue), p.assignment.map(_.slot.unwrap).getOrElse(0)))
              .map(p => LightningTalkView(p.speakerName, p.assignment.map(_.night.toString), p.assignment.map(_.slot.unwrap), p.slackThreadUrl)),
          )

  val listHackathonProjects =
    readOnlyTool("list_hackathon_projects")
      .description("Hackathon projects with their owner and members.")
      .handle[HackathonProjectService, Nothing, Projects]:
        ZIO.serviceWithZIO[HackathonProjectService](_.snapshot).map: state =>
          Projects(
            state.projects.values.toList
              .sortBy(_.createdAtEpochMs)
              .map(p => ProjectView(p.title.unwrap, p.ownerDisplayName.getOrElse(p.owner.unwrap), p.members.map(_.person.unwrap), p.slackThreadUrl)),
          )

  val server =
    McpServer("openspaces", "1.0.0")
      .instructions(
        "Read-only view of an open-space unconference: proposed discussion topics and their votes, " +
          "the room/time schedule, social activities, lightning talks and hackathon projects. " +
          "Times are the event's local time.",
      )
      .tool(listTopics)
      .tool(getSchedule)
      .tool(listActivities)
      .tool(listLightningTalks)
      .tool(listHackathonProjects)

  /** Accept a GitHub token whose owner is an admin or an approved user. */
  private[mcp] def verify(token: String): URIO[GitHubTokenResolver & UserRepository & AdminConfig, Boolean] =
    (for
      login    <- ZIO.serviceWithZIO[GitHubTokenResolver](_.loginFor(token))
      isAdmin  <- ZIO.serviceWith[AdminConfig](_.isAdmin(login))
      approved <- if isAdmin then ZIO.succeed(true) else ZIO.serviceWithZIO[UserRepository](_.isApproved(login))
    yield approved).catchAll(error => ZIO.logInfo(s"MCP token refused: ${error.getMessage}").as(false))

  /** `POST /mcp`. The handshake is answered without a token so clients can discover the server,
    * then every tool call needs one.
    */
  val routes =
    server.statelessRoutes @@ StaticBearer.aspect(verify, open = StaticBearer.Handshake)
