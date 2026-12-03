package runner.bots

import runner.*

class GreedyBot(seed: Long = 101L) extends CyberBot:

  override def name: String = "GreedyBot"

  override def decide(observation: Observation): Action =
    val hero = observation.hero
    observation.upcoming match
      case Nil => Action.KeepRunning
      case next :: rest =>
        val safe = Physics.actions.filter(a =>
          !Physics.hitsWall(hero.lane, a) && Physics.isSafe(hero, a, next)
        )
        if safe.isEmpty then Action.KeepRunning
        else
          safe.maxBy { a =>
            val (lane, stance) = Physics.step(hero.lane, a)
            val now = Physics.coins(stance, lane, next)
            val later = rest.headOption.fold(0)(s => Physics.coins(Stance.Running, lane, s))
            now * 10 + later
          }
