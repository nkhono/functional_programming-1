package runner.bots

import runner.*

class RandomBot(seed: Long = 42L) extends CyberBot:

  override def name: String = "RandomWalkerBot"

  private def mix(x: Long): Long =
    val a = (x ^ (x >>> 30)) * 0xbf58476d1ce4e5b9L
    val b = (a ^ (a >>> 27)) * 0x94d049bb133111ebL
    b ^ (b >>> 31)

  override def decide(observation: Observation): Action =
    val hero = observation.hero
    val safeLateralActions = hero.lane match
      case Lane.Left   => List(Action.KeepRunning, Action.KeepRunning, Action.Jump, Action.Duck, Action.MoveRight)
      case Lane.Right  => List(Action.KeepRunning, Action.KeepRunning, Action.Jump, Action.Duck, Action.MoveLeft)
      case Lane.Center => List(Action.KeepRunning, Action.KeepRunning, Action.Jump, Action.Duck, Action.MoveLeft, Action.MoveRight)

    val idx = java.lang.Math.floorMod(mix(seed * 31L + hero.distance), safeLateralActions.length.toLong).toInt
    safeLateralActions(idx)
