package co.wtf.openspaces.mcp

import co.wtf.openspaces.SessionService
import co.wtf.openspaces.activities.{ActivityService, ActivityState}
import co.wtf.openspaces.discussions.{Discussion, DiscussionState, DiscussionStore}
import com.jamesward.ziohttp.mcp.*
import neotype.unwrap
import zio.*
import zio.schema.*
import zio.schema.annotation.description

/** MCP events (the `io.modelcontextprotocol/events` extension, SEP-3415): what changes in the
  * schedule, for agents to react to instead of polling the tools.
  *
  * Every message the server broadcasts to WebSocket clients ([[SessionService.serverUpdates]])
  * makes this compare the schedule with its previous snapshot and emit what changed. Comparing
  * snapshots, rather than translating each action, also covers bulk changes such as the
  * auto-scheduler's, and an update missed while starting up is caught by the next comparison.
  */
final class ScheduleEvents(
  scheduleChanged: McpEventBuffer[ScheduleEvents.TopicScheduleChanged],
  proposed: McpEventBuffer[ScheduleEvents.TopicProposed],
  activityCreated: McpEventBuffer[ScheduleEvents.ActivityCreated],
):
  import ScheduleEvents.*

  val extension: McpExtensions[Any] =
    McpEvents(
      McpEvent("topic.schedule_changed")
        .description("A topic got a room and time, moved, or was taken off the schedule. Filter by topic ids to follow some.")
        .buffered[TopicFilter, TopicScheduleChanged](scheduleChanged, (filter, event, _) =>
          Option.when(filter.topicIds.forall(_.contains(event.topicId)))(event),
        ),
      McpEvent("topic.proposed")
        .description("Someone proposed a new discussion topic.")
        .buffered(proposed),
      McpEvent("activity.created")
        .description("Someone created a social activity.")
        .buffered(activityCreated),
    ).fold(e => throw IllegalStateException(e.toString), identity)

  def emit(changes: Changes): UIO[Unit] =
    ZIO.foreachDiscard(changes.scheduleChanged)(e => scheduleChanged.emit(e, Some(e.eventId))) *>
      ZIO.foreachDiscard(changes.proposed)(e => proposed.emit(e, Some(s"topic-${e.topicId}-proposed"))) *>
      ZIO.foreachDiscard(changes.activitiesCreated)(e => activityCreated.emit(e, Some(s"activity-${e.activityId}-created")))

object ScheduleEvents:

  case class EventSlot(day: String, start: String, end: String, room: String) derives Schema

  case class TopicScheduleChanged(
    topicId: Long,
    title: String,
    facilitator: String,
    @description("Where it was; absent when it wasn't scheduled.")
    from: Option[EventSlot],
    @description("Where it is now; absent when it was taken off the schedule.")
    to: Option[EventSlot],
  ) derives Schema:
    /** Same change, same id: lets clients drop a repeat. */
    def eventId: String = s"topic-$topicId-${to.fold("unscheduled")(s => s"${s.day}T${s.start}@${s.room}")}"

  case class TopicProposed(topicId: Long, title: String, facilitator: String) derives Schema

  case class ActivityCreated(activityId: Long, description: String, creator: String, eventTime: String) derives Schema

  case class TopicFilter(
    @description("Only these topic ids (from list_topics or my_schedule). Omit for every topic.")
    topicIds: Option[List[Long]],
  ) derives Schema

  case class Snapshot(discussions: DiscussionState, activities: ActivityState)

  case class Changes(
    scheduleChanged: List[TopicScheduleChanged],
    proposed: List[TopicProposed],
    activitiesCreated: List[ActivityCreated],
  )

  private def slot(d: Discussion): Option[EventSlot] =
    d.roomSlot.map: rs =>
      EventSlot(
        rs.timeSlot.startTime.toLocalDate.toString,
        rs.timeSlot.startTime.toLocalTime.toString,
        rs.timeSlot.endTime.toLocalTime.toString,
        rs.room.name,
      )

  private def facilitator(d: Discussion): String = d.facilitatorDisplayName.getOrElse(d.facilitator.unwrap)

  /** What changed from `before` to `after`, in id order. A topic deleted while scheduled is
    * reported as taken off the schedule.
    */
  def changes(before: Snapshot, after: Snapshot): Changes =
    val old = before.discussions.data
    val now = after.discussions.data
    val scheduleChanged =
      (old.keySet ++ now.keySet).toList.sortBy(_.unwrap).flatMap { id =>
        val was = old.get(id).flatMap(slot)
        val is = now.get(id).flatMap(slot)
        Option.when(was != is)(now.get(id).orElse(old.get(id))).flatten.map(d =>
          TopicScheduleChanged(id.unwrap, d.topic.unwrap, facilitator(d), was, is),
        )
      }
    val proposed =
      now.values.filterNot(d => old.contains(d.id)).toList.sortBy(_.id.unwrap)
        .map(d => TopicProposed(d.id.unwrap, d.topic.unwrap, facilitator(d)))
    val activitiesCreated =
      after.activities.activities.values.filterNot(a => before.activities.activities.contains(a.id)).toList.sortBy(_.id.unwrap)
        .map(a => ActivityCreated(a.id.unwrap, a.descriptionText, a.creatorName, a.eventTime.toString))
    Changes(scheduleChanged, proposed, activitiesCreated)

  private val snapshot: URIO[DiscussionStore & ActivityService, Snapshot] =
    for
      discussions <- ZIO.serviceWithZIO[DiscussionStore](_.snapshot)
      activities  <- ZIO.serviceWithZIO[ActivityService](_.snapshot)
    yield Snapshot(discussions, activities)

  /** Buffers an hour of events, and follows the server's updates for as long as the app runs. */
  val layer: ZLayer[SessionService & DiscussionStore & ActivityService, Nothing, ScheduleEvents] =
    ZLayer.scoped:
      for
        scheduleChanged <- McpEventBuffer.make[TopicScheduleChanged](maxAge = 1.hour)
        proposed        <- McpEventBuffer.make[TopicProposed](maxAge = 1.hour)
        activities      <- McpEventBuffer.make[ActivityCreated](maxAge = 1.hour)
        events           = ScheduleEvents(scheduleChanged, proposed, activities)
        last            <- snapshot.flatMap(Ref.make)
        session         <- ZIO.service[SessionService]
        env             <- ZIO.environment[DiscussionStore & ActivityService]
        _               <- session.serverUpdates
                             .mapZIO(_ =>
                               snapshot.provideEnvironment(env).flatMap(now => last.getAndSet(now).flatMap(before => events.emit(changes(before, now)))),
                             )
                             .runDrain
                             .forkScoped
      yield events
