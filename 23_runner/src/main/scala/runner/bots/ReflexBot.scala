package runner.bots

import runner.*

class ReflexBot(seed: Long = 202L) extends CyberBot:

  override def name: String = "ReflexBot"

  override def decide(observation: Observation): Action =
    observation.upcoming.headOption match
      case None => Action.KeepRunning
      case Some(next) =>
        Physics.actions
          .find(a => !Physics.hitsWall(observation.hero.lane, a) && Physics.isSafe(observation.hero, a, next))
          .getOrElse(Action.KeepRunning)
