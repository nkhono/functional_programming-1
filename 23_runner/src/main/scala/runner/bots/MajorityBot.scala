package runner.bots

import runner.*

class MajorityBot(greedy: CyberBot, reflex: CyberBot, strategic: StrategicBot) extends CyberBot:

  def this(seed: Long = 2026L) = this(
    new GreedyBot(seed + 101L),
    new ReflexBot(seed + 202L),
    new StrategicBot(seed + 303L)
  )

  override def name: String = "MajorityEnsembleBot"

  override def decide(observation: Observation): Action =
    val action = decideNow(observation)
    if warmUp(observation) < 0 then Action.KeepRunning else action

  private def decideNow(observation: Observation): Action =
    val analysis = strategic.analyze(observation)
    val strategicVote = strategic.best(analysis)
    if observation.timeBudgetNanos < MajorityBot.FastPathNanos then strategicVote
    else vote(observation, analysis, strategicVote)

  private def warmUp(observation: Observation): Int =
    if observation.timeBudgetNanos < MajorityBot.WarmUpFromNanos || observation.hero.distance < MajorityBot.WarmUpFromTick then 0
    else
      val rounds = math.min(MajorityBot.MaxWarmUpRounds, observation.timeBudgetNanos / MajorityBot.NanosPerWarmUpRound).toInt
      val fast = observation.copy(timeBudgetNanos = MajorityBot.FastPathNanos / 2)
      (1 to rounds).count(_ => decideNow(fast) == Action.KeepRunning)

  private def vote(observation: Observation, analysis: List[(Action, StrategicBot.Score)], strategicVote: Action): Action =
    val ranked: List[Action] =
      List(strategicVote, reflex.decide(observation), greedy.decide(observation))

    val viable = strategic.viable(analysis)
    val allowed = observation.upcoming.headOption match
      case Some(next) =>
        ranked.filter(a => Physics.isSafe(observation.hero, a, next) && viable.contains(a))
      case None => ranked

    if allowed.isEmpty then strategicVote
    else
      val counts = allowed.groupBy(identity).view.mapValues(_.size).toMap
      val maxVotes = counts.values.max
      allowed.find(a => counts(a) == maxVotes).get

object MajorityBot:
  val FastPathNanos: Long = 200_000L
  val WarmUpFromNanos: Long = 5_000_000L
  val NanosPerWarmUpRound: Long = 400_000L
  val MaxWarmUpRounds: Int = 80
  val WarmUpFromTick: Int = 5
