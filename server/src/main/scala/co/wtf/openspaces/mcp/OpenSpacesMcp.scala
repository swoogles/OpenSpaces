package co.wtf.openspaces.mcp

import co.wtf.openspaces.Person
import co.wtf.openspaces.activities.{Activity, ActivityService}
import co.wtf.openspaces.auth.AdminConfig
import co.wtf.openspaces.db.UserRepository
import co.wtf.openspaces.discussions.{Discussion, DiscussionState, DiscussionStore, VotePosition}
import co.wtf.openspaces.github.GitHubTokenResolver
import co.wtf.openspaces.hackathon.{HackathonProject, HackathonProjectService}
import co.wtf.openspaces.lightning_talks.LightningTalkService
import co.wtf.openspaces.weather.{DailyForecast, WeatherService}
import co.wtf.openspaces.lighting_talks.{LightningTalkProposal, LightningTalkState}
import com.jamesward.ziohttp.mcp.*
import co.wtf.openspaces.mcp.oauth.McpOAuth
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
  * Tools that answer "my ..." questions read the caller's login from [[caller]].
  * No tool changes data.
  */
object OpenSpacesMcp:

  /** Everything the MCP routes need. */
  type Env = GitHubTokenResolver & UserRepository & AdminConfig & DiscussionStore & ActivityService &
    LightningTalkService & HackathonProjectService & WeatherService & co.wtf.openspaces.auth.AuthenticatedTicketService &
    co.wtf.openspaces.ChaosControl

  /** The person whose token is on the current request, for tools that answer "my ..." questions.
    * zio-http-mcp only fills in `ctx.principal` in OAuth mode (`.auth(...)`), which GitHub tokens
    * don't fit, so the routes resolve the token themselves and set this for the request.
    */
  // Defined first: the tools below use it while the object initializes.
  val caller: FiberRef[Option[Person]] =
    Unsafe.unsafe(implicit unsafe => FiberRef.unsafe.make(Option.empty[Person]))

  /** The request's User-Agent (which host: `openai-mcp/...`, `Claude-User`, ...), for diagnostics. */
  val callerAgent: FiberRef[Option[String]] =
    Unsafe.unsafe(implicit unsafe => FiberRef.unsafe.make(Option.empty[String]))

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

  case class MySchedule(
    @description("The caller's GitHub login.")
    you: String,
    @description("Topics you facilitate.")
    facilitating: List[TopicView],
    @description("Other topics you voted Interested in.")
    interestedIn: List[TopicView],
    @description("Activities you created or joined.")
    activities: List[ActivityView],
    lightningTalk: Option[LightningTalkView],
    hackathonProject: Option[ProjectView],
  ) derives Schema

  // ---- Inputs ----

  case class TopicFilter(
    @description("Only topics with a room and time (true), only unscheduled ones (false), or all (omit).")
    scheduled: Option[Boolean],
  ) derives Schema

  case class TopicQuery(
    @description("Words to look for in topic titles and facilitator names, e.g. \"kubernetes testing\". Every word must match; case is ignored.")
    query: String,
  ) derives Schema

  case class WeatherQuery(
    @description("First day, ISO date such as 2026-03-03. Omit for today (event time zone).")
    start: Option[String],
    @description("Number of days, 1 to 16. Omit for 7.")
    days: Option[Int],
  ) derives Schema

  case class WeatherForecast(days: List[DailyForecast]) derives Schema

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

  /** Topics whose title or facilitator contains every word of `query`, ignoring case. */
  def findTopics(state: DiscussionState, query: String): Topics =
    val words = query.toLowerCase.split("\\s+").filter(_.nonEmpty).toList
    val sorted = topics(state, scheduled = None).topics
    Topics(sorted.filter(t => words.forall(w => s"${t.title} ${t.facilitator}".toLowerCase.contains(w))))

  private def activityView(a: Activity): ActivityView =
    ActivityView(a.descriptionText, a.creatorName, a.eventTime.toString, a.members.map(_.person.unwrap), a.slackThreadUrl)

  private def talkView(p: LightningTalkProposal): LightningTalkView =
    LightningTalkView(p.speakerName, p.assignment.map(_.night.toString), p.assignment.map(_.slot.unwrap), p.slackThreadUrl)

  private def projectView(p: HackathonProject): ProjectView =
    ProjectView(p.title.unwrap, p.ownerDisplayName.getOrElse(p.owner.unwrap), p.members.map(_.person.unwrap), p.slackThreadUrl)

  /** Everything `person` is part of, in time order where there is a time. */
  def mySchedule(
    person: Person,
    discussions: DiscussionState,
    activities: co.wtf.openspaces.activities.ActivityState,
    talks: LightningTalkState,
    projects: co.wtf.openspaces.hackathon.HackathonProjectState,
  ): MySchedule =
    val all = discussions.data.values.toList
      .sortBy(d => (d.roomSlot.map(_.timeSlot.startTime.toString).getOrElse("~"), d.id.unwrap))
    val (facilitating, others) = all.partition(_.facilitator == person)
    MySchedule(
      you = person.unwrap,
      facilitating = facilitating.map(topicView),
      interestedIn = others
        .filter(_.interestedParties.exists(f => f.voter == person && f.position == VotePosition.Interested))
        .map(topicView),
      activities = activities.activities.values.toList
        .filter(a => a.creator == person || a.hasMember(person))
        .sortBy(_.eventTime.toString)
        .map(activityView),
      lightningTalk = talks.proposalForSpeaker(person).map(talkView),
      hackathonProject = projects.personCurrentProject(person).map(projectView),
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

  val findTopicsTool =
    readOnlyTool("find_topics")
      .description("Search topics by words in the title or facilitator name. Cheaper than list_topics for a specific subject.")
      .handle[DiscussionStore, Nothing, TopicQuery, Topics]: q =>
        ZIO.serviceWithZIO[DiscussionStore](_.snapshot).map(findTopics(_, q.query))

  val getMySchedule =
    readOnlyTool("my_schedule")
      .description(
        "Everything the signed-in user (the owner of the GitHub token) is part of: topics they facilitate, " +
          "topics they voted Interested in, activities, their lightning talk and hackathon project.",
      )
      .handle[DiscussionStore & ActivityService & LightningTalkService & HackathonProjectService, ToolError, MySchedule]:
        for
          person      <- caller.get.someOrFail(ToolError("No signed-in user for this request."))
          discussions <- ZIO.serviceWithZIO[DiscussionStore](_.snapshot)
          activities  <- ZIO.serviceWithZIO[ActivityService](_.snapshot)
          talks       <- ZIO.serviceWithZIO[LightningTalkService](_.snapshot)
          projects    <- ZIO.serviceWithZIO[HackathonProjectService](_.snapshot)
        yield mySchedule(person, discussions, activities, talks, projects)

  val weatherForecast =
    readOnlyTool("weather_forecast")
      .description(
        "Daily weather forecast at the event location (high/low °F, precipitation, snowfall, wind), " +
          "about 16 days ahead at most. Useful with list_activities for planning outdoor activities.",
      )
      .annotations(openWorld = OptBool.True)
      .handle[WeatherService, ToolError, WeatherQuery, WeatherForecast]: q =>
        for
          today <- Clock.instant.map(_.atZone(co.wtf.openspaces.discussions.SchedulingService.conferenceZone).toLocalDate)
          start <- q.start match
                     case None      => ZIO.succeed(today)
                     case Some(raw) =>
                       ZIO.attempt(java.time.LocalDate.parse(raw.trim)).orElseFail(ToolError(s"Not an ISO date: $raw"))
          days   = q.days.getOrElse(7).max(1).min(16)
          result <- ZIO.serviceWithZIO[WeatherService](_.dailyForecast(start, days)).mapError(ToolError(_))
        yield WeatherForecast(result)

  case class ChaosRequest(
    @description("schedule: a random schedule change every 10 seconds; full: random votes, topics and activities about every second; hackathon: random hackathon project changes.")
    mode: String,
    @description("true to start, false to stop.")
    on: Boolean,
  ) derives Schema

  case class ChaosStatus(schedule: Boolean, full: Boolean, hackathon: Boolean, watch: String) derives Schema

  val setChaos =
    McpTool("set_chaos")
      .description(
        "Admins only: turn the app's chaos modes on or off, so the schedule changes by itself (demos, testing). " +
          "To let the user watch the changes, call show_schedule (or show_latest_update) afterwards; to check that " +
          "the view really receives and renders them, call get_view_diagnostics about 20 seconds later.",
      )
      .annotations(readOnly = OptBool.False, destructive = OptBool.False, idempotent = OptBool.True, openWorld = OptBool.False)
      .handle[co.wtf.openspaces.ChaosControl & AdminConfig, ToolError, ChaosRequest, ChaosStatus]: request =>
        import co.wtf.openspaces.ChaosControl
        for
          who   <- caller.get
          admin <- ZIO.serviceWith[AdminConfig](config => who.exists(p => config.isAdmin(p.unwrap)))
          _     <- ZIO.fail(ToolError("Only OpenSpaces admins can change chaos modes.")).unless(admin)
          mode  <- ZIO.fromOption(ChaosControl.Mode.values.find(_.toString.equalsIgnoreCase(request.mode.trim)))
                     .orElseFail(ToolError(s"Unknown mode '${request.mode}': use schedule, full or hackathon."))
          now   <- ZIO.serviceWithZIO[ChaosControl](_.set(mode, request.on))
        yield ChaosStatus(now.schedule, now.full, now.hackathon,
          "To watch the changes live, call show_schedule: it opens the schedule as a view that updates in real time.")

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
              .map(activityView),
          )

  val listLightningTalks =
    readOnlyTool("list_lightning_talks")
      .description("Lightning talk proposals, with the night and slot for those already assigned.")
      .handle[LightningTalkService, Nothing, LightningTalks]:
        ZIO.serviceWithZIO[LightningTalkService](_.snapshot).map: state =>
          LightningTalks(
            state.proposals.values.toList
              .sortBy(p => (p.assignment.map(_.night.ordinal).getOrElse(Int.MaxValue), p.assignment.map(_.slot.unwrap).getOrElse(0)))
              .map(talkView),
          )

  val listHackathonProjects =
    readOnlyTool("list_hackathon_projects")
      .description("Hackathon projects with their owner and members.")
      .handle[HackathonProjectService, Nothing, Projects]:
        ZIO.serviceWithZIO[HackathonProjectService](_.snapshot).map: state =>
          Projects(
            state.projects.values.toList
              .sortBy(_.createdAtEpochMs)
              .map(projectView),
          )

  /** The Apps extension (SEP-1865), declared so hosts that render views offer show_schedule's. */
  private val appsExtension: McpExtensions[Any] =
    McpExtensions(McpApps.serverExtension).fold(e => throw IllegalStateException(e.toString), identity)

  /** @param baseUrl the web app's public URL, where the schedule view loads its script and styles
    * @param events  schedule change events (none in tests that don't need them)
    */
  def server(baseUrl: String, oauth: McpOAuth, events: Option[McpExtensions[Any]] = None) =
    val scheduleApp = ScheduleApp(baseUrl)
    val extensions = events.fold(appsExtension)(e => (appsExtension ++ e).fold(err => throw IllegalStateException(err.toString), identity))
    McpServer("openspaces", "1.0.0")
      .auth(oauth.auth)
      .withExtensions(extensions)
      .instructions(
        "Read-only view of an open-space unconference: proposed discussion topics and their votes, " +
          "the room/time schedule, social activities, lightning talks and hackathon projects. " +
          "Times are the event's local time. For questions about the user's own plans (\"my sessions\", " +
          "\"what am I in\"), use my_schedule; it knows who the user is from their token. To show the " +
          "schedule itself, use show_schedule.",
      )
      .tool(scheduleApp.showSchedule)
      .tool(scheduleApp.scheduleState)
      .tool(scheduleApp.liveTicket)
      .tool(scheduleApp.reportViewStatus)
      .tool(scheduleApp.viewDiagnostics)
      .tool(scheduleApp.showLatestUpdate)
      .tool(setChaos)
      .resource(scheduleApp.view)
      .resource(scheduleApp.latestView)
      .tool(getMySchedule)
      .tool(findTopicsTool)
      .tool(listTopics)
      .tool(getSchedule)
      .tool(weatherForecast)
      .tool(listActivities)
      .tool(listLightningTalks)
      .tool(listHackathonProjects)

  /** The login behind the request's bearer token, for [[caller]]. The auth has already checked it. */
  private def callerOf(oauth: McpOAuth, request: Request): URIO[GitHubTokenResolver, Option[Person]] =
    request.header(Header.Authorization) match
      case Some(Header.Authorization.Bearer(token)) => oauth.loginOf(token.value.asString).map(_.map(Person(_)))
      case _                                         => ZIO.none

  /** `/mcp` (OAuth-protected, with its protected resource metadata) and the authorization server's
    * own routes (`/.well-known/oauth-authorization-server`, the `oauth` endpoints and `/callback/mcp`).
    */
  def routes(baseUrl: String, oauth: McpOAuth, events: Option[McpExtensions[Any]] = None) =
    server(baseUrl, oauth, events).statelessRoutes
      .transform(handler => Handler.fromFunctionZIO[Request](request =>
        callerOf(oauth, request).flatMap(person =>
          ZIO.scoped(caller.locally(person)(callerAgent.locally(request.rawHeader("user-agent"))(handler(request)))),
        ),
      ))
      ++ oauth.routes
