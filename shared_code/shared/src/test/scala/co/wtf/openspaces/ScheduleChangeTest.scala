package co.wtf.openspaces

import co.wtf.openspaces.discussions.*
import neotype.unwrap
import zio.test.*

/** The latest-update view says each change as kind, topic, before and after. */
object ScheduleChangeTest extends ZIOSpecDefault:
  private val state = DiscussionState.exampleWithDiscussions
  private val scheduled = state.data.values.filter(_.roomSlot.isDefined).toList.sortBy(_.id.unwrap)
  private val unscheduledTopic = state.data.values.find(_.roomSlot.isEmpty)

  def spec = suite("ScheduleChange.describe")(
    test("unscheduling a topic: Unscheduled, from its room and time to 'Not scheduled'") {
      val topic = scheduled.head
      val change = ScheduleChange.describe(state, DiscussionActionConfirmed.SetRoomSlot(topic.id, None))
      assertTrue(change == Some(ScheduleChange("Unscheduled", topic.topicName, topic.roomSlot.get.displayString, "Not scheduled")))
    },
    test("moving a scheduled topic to another topic's slot is a Move with both places") {
      val (first, second) = (scheduled(0), scheduled(1))
      val change = ScheduleChange.describe(state, DiscussionActionConfirmed.SetRoomSlot(first.id, second.roomSlot))
      assertTrue(change.map(_.kind) == Some("Moved"), change.map(_.next) == Some(second.roomSlot.get.displayString))
    },
    test("swapping names both topics") {
      val (first, second) = (scheduled(0), scheduled(1))
      val change = ScheduleChange.describe(
        state,
        DiscussionActionConfirmed.SwapTopics(first.id, second.roomSlot.get, second.id, first.roomSlot.get),
      )
      assertTrue(change.map(_.topic) == Some(s"${first.topicName} ⇄ ${second.topicName}"), change.map(_.kind) == Some("Swapped"))
    },
    test("a vote counts before and after") {
      val topic = scheduled.head
      val voter = Person("change-test-voter")
      val change = ScheduleChange.describe(state, DiscussionActionConfirmed.Vote(topic.id, Feedback(voter, VotePosition.Interested)))
      assertTrue(change == Some(ScheduleChange("Vote", topic.topicName, s"${topic.votes} votes", s"${topic.votes + 1} votes")))
    },
    test("scheduling an unscheduled topic is Scheduled; state replacements aren't changes") {
      val slot = scheduled.head.roomSlot
      val change = unscheduledTopic.flatMap(t => ScheduleChange.describe(state, DiscussionActionConfirmed.SetRoomSlot(t.id, slot)))
      assertTrue(
        unscheduledTopic.isEmpty || change.map(_.kind) == Some("Scheduled"),
        ScheduleChange.describe(state, DiscussionActionConfirmed.StateReplace(Nil, Nil)).isEmpty,
      )
    },
  )
