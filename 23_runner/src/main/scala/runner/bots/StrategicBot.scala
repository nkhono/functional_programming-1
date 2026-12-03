package runner.bots

import runner.*
import runner.bots.StrategicBot.Score

class StrategicBot(seed: Long = 303L) extends CyberBot:

  override def name: String = "StrategicBot"

  private def depthFor(budgetNanos: Long): Int =
    if budgetNanos >= 5_000_000L then 9
    else if budgetNanos >= 1_000_000L then 6
    else if budgetNanos >= 150_000L then 4
    else 3

  private type Value = (Int, Int, Int)
  private val dead: Value = (0, 0, 0)
  private val zero: Vector[Value] = Vector.fill(3)(dead)

  def analyze(observation: Observation): List[(Action, Score)] =
    val hero = observation.hero
    val horizon = observation.upcoming.take(depthFor(observation.timeBudgetNanos)).map(Physics.Prof.of)
    val timeoutRisk = observation.timeBudgetNanos < StrategicBot.TimeoutRiskNanos
    val withNext = horizon.zipWithIndex.map((slice, i) => (slice, horizon.drop(i + 1).take(StrategicBot.MissedTicks)))

    withNext match
      case Nil => List(Action.KeepRunning -> (0, 0, 0, 0))
      case (head, aheadOfHead) :: tail =>
        val tailValues = tail.foldRight(zero) { case ((slice, ahead), next) => layer(slice, ahead, next, timeoutRisk) }

        Physics.actions
          .filterNot(a => Physics.hitsWall(hero.lane, a))
          .map { a =>
            val (lane, stance) = Physics.step(hero.lane, a)
            val score: Score =
              if head.survives(stance, lane) then
                val (alive, robust, gold) = tailValues(lane.ordinal)
                (
                  alive + 1,
                  robust + keepSafe(lane, aheadOfHead, timeoutRisk),
                  gold + head.coins(stance, lane),
                  if lane == Lane.Center then 1 else 0
                )
              else (0, 0, 0, 0)
            a -> score
          }

  def best(scored: List[(Action, Score)]): Action = scored.maxBy(_._2)._1

  def viable(scored: List[(Action, Score)]): Set[Action] =
    val top = scored.map(s => (s._2._1, s._2._2)).max
    scored.filter(s => (s._2._1, s._2._2) == top).map(_._1).toSet

  override def decide(observation: Observation): Action = best(analyze(observation))

  private def keepSafe(lane: Lane, ahead: List[Physics.Prof], timeoutRisk: Boolean): Int =
    if timeoutRisk then ahead.takeWhile(_.survives(Stance.Running, lane)).size else 0

  private def layer(slice: Physics.Prof, ahead: List[Physics.Prof], next: Vector[Value], timeoutRisk: Boolean): Vector[Value] =
    Lane.values.toVector.map { lane =>
      Physics.actions.map { a =>
        val (l2, st) = Physics.step(lane, a)
        if slice.survives(st, l2) then
          val (alive, robust, gold) = next(l2.ordinal)
          (alive + 1, robust + keepSafe(l2, ahead, timeoutRisk), gold + slice.coins(st, l2))
        else dead
      }.max
    }

object StrategicBot:
  type Score = (Int, Int, Int, Int)

  val TimeoutRiskNanos: Long = 1_000_000L

  val MissedTicks: Int = 2
