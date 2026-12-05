package co.wtf.openspaces.discussions

import co.wtf.openspaces.{RoomSlot, TopicId}
import neotype.unwrap
import zio.json.*

/** One confirmed discussion event, said the way a person would: what kind of change, to which
  * topic, and the value before and after. Built by comparing the state before and after the event,
  * so it reads the same whoever sent it (a user, the auto-scheduler or chaos mode).
  */
case class ScheduleChange(kind: String, topic: String, previous: String, next: String) derives JsonCodec

object ScheduleChange:
  private val unscheduled = "Not scheduled"

  private def place(slot: Option[RoomSlot]): String = slot.fold(unscheduled)(_.displayString)

  /** What `event` changes in `before`, or None for events that change nothing a person would see
    * (state replacements, rejections, Slack links).
    */
  def describe(before: DiscussionState, event: DiscussionActionConfirmed): Option[ScheduleChange] =
    val after = before(event)
    def was(id: TopicId) = before.data.get(id)
    def now(id: TopicId) = after.data.get(id)
    def name(id: TopicId) = now(id).orElse(was(id)).fold(s"Topic ${id.unwrap}")(_.topicName)
    event match
      case DiscussionActionConfirmed.SetRoomSlot(id, slot) =>
        val previous = was(id).flatMap(_.roomSlot)
        val kind = (previous, slot) match
          case (None, Some(_))    => "Scheduled"
          case (Some(_), None)    => "Unscheduled"
          case _                  => "Moved"
        Some(ScheduleChange(kind, name(id), place(previous), place(slot)))
      case DiscussionActionConfirmed.SwapTopics(first, firstSlot, second, _) =>
        Some(ScheduleChange("Swapped", s"${name(first)} ⇄ ${name(second)}", place(was(first).flatMap(_.roomSlot)), firstSlot.displayString))
      case DiscussionActionConfirmed.Vote(id, _) =>
        Some(ScheduleChange("Vote", name(id), s"${was(id).fold(0)(_.votes)} votes", s"${now(id).fold(0)(_.votes)} votes"))
      case DiscussionActionConfirmed.Rename(id, topic) =>
        Some(ScheduleChange("Renamed", topic.unwrap, was(id).fold("")(_.topicName), topic.unwrap))
      case DiscussionActionConfirmed.AddResult(discussion) =>
        Some(ScheduleChange("Proposed", discussion.topicName, "—", s"Proposed by ${discussion.facilitatorName}"))
      case DiscussionActionConfirmed.Delete(id) =>
        Some(ScheduleChange("Deleted", name(id), place(was(id).flatMap(_.roomSlot)), "Deleted"))
      case DiscussionActionConfirmed.SetLockedTimeslot(id, locked) =>
        Some(ScheduleChange(if locked then "Locked" else "Unlocked", name(id), if locked then "Unlocked" else "Locked", if locked then "Locked" else "Unlocked"))
      case DiscussionActionConfirmed.FacilitatorChanged(id, _, _) =>
        Some(ScheduleChange("New facilitator", name(id), was(id).fold("")(_.facilitatorName), now(id).fold("")(_.facilitatorName)))
      case DiscussionActionConfirmed.ResetUser(person, deleted, cleared) =>
        Some(ScheduleChange("User reset", person.unwrap, s"${deleted.size} topics, ${cleared.size} votes", "Removed"))
      case _: DiscussionActionConfirmed.SlackThreadLinked | _: DiscussionActionConfirmed.StateReplace |
          _: DiscussionActionConfirmed.Rejected | _: DiscussionActionConfirmed.Unauthorized =>
        None
