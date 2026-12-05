package co.wtf.openspaces

import zio.*

/** The chaos switches (random activity, for demos and load): what the admin API and the
  * `set_chaos` MCP tool turn on and off. [[RandomActionSpawner]] runs them.
  */
trait ChaosControl:
  def status: UIO[ChaosControl.Status]
  def set(mode: ChaosControl.Mode, on: Boolean): UIO[ChaosControl.Status]

object ChaosControl:
  enum Mode:
    /** One random schedule change (move, swap, unschedule) every 10 seconds. */
    case Schedule
    /** Random votes, topics and activities, about every second. */
    case Full
    /** Random hackathon project changes every 3 seconds. */
    case Hackathon

  final case class Status(schedule: Boolean, full: Boolean, hackathon: Boolean)

  val fromSpawner: URLayer[RandomActionSpawner, ChaosControl] =
    ZLayer.fromFunction((spawner: RandomActionSpawner) => spawner: ChaosControl)
