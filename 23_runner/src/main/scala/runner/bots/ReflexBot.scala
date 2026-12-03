package runner.bots

import runner.*

/**
 * ReflexBot, O(1): дивиться лише на observation.upcoming.head.
 * Перебирає дії у фіксованому порядку і бере першу безпечну (без ударів у стіну тунелю).
 * Якщо безпечних немає - KeepRunning.
 */
class ReflexBot(seed: Long = 202L) extends CyberBot:

  override def name: String = "ReflexBot"

  override def decide(observation: Observation): Action =
    observation.upcoming.headOption match
      case None => Action.KeepRunning
      case Some(next) =>
        Physics.actions
          .find(a => !Physics.hitsWall(observation.hero.lane, a) && Physics.isSafe(observation.hero, a, next))
          .getOrElse(Action.KeepRunning)
