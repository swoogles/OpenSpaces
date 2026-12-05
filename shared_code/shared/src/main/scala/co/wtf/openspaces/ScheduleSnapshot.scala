package co.wtf.openspaces

import co.wtf.openspaces.activities.{Activity, ActivityState}
import co.wtf.openspaces.discussions.{DaySlots, Discussion, DiscussionState}
import co.wtf.openspaces.lighting_talks.{LightningTalkProposal, LightningTalkState}
import neotype.unwrap
import neotype.interop.ziojson.given
import zio.json.*

/** Everything the schedule shows, in one value: what the MCP `schedule_state` tool sends to the
  * agent view. It is built from the same codecs as the WebSocket messages, so the view decodes
  * exactly what the web app does.
  *
  * @param you the person the request was made for, when known
  */
case class ScheduleSnapshot(
  you: Option[Person],
  slots: List[DaySlots],
  discussions: List[Discussion],
  activities: List[Activity],
  lightningTalks: List[LightningTalkProposal],
) derives JsonCodec:
  def discussionState: DiscussionState = DiscussionState(slots, discussions.map(d => d.id -> d).toMap)
  def activityState: ActivityState = ActivityState(activities.map(a => a.id -> a).toMap)
  def lightningTalkState: LightningTalkState = LightningTalkState(lightningTalks.map(p => p.id -> p).toMap)

object ScheduleSnapshot:
  def apply(
    you: Option[Person],
    discussions: DiscussionState,
    activities: ActivityState,
    lightningTalks: LightningTalkState,
  ): ScheduleSnapshot =
    ScheduleSnapshot(
      you,
      discussions.slots,
      discussions.data.values.toList.sortBy(_.id.unwrap),
      activities.activities.values.toList.sortBy(_.id.unwrap),
      lightningTalks.proposals.values.toList.sortBy(_.id.unwrap),
    )
