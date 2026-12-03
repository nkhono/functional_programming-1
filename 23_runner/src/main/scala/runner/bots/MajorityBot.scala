package runner.bots

import runner.*

/**
 * Ансамбль MISD з виправленими пастками стартового шаблону.
 *
 * 1. Safety Veto: голоси, що гарантовано ведуть до зіткнення на найближчому зрізі,
 *    відкидаються ДО підрахунку (раніше два "самогубні" голоси могли перебити безпечний).
 * 2. Нічия 1:1:1: пріоритет безпечних алгоритмів - StrategicBot, потім ReflexBot, потім GreedyBot
 *    (раніше вигравав перший у списку, тобто Greedy).
 */
class MajorityBot(greedy: CyberBot, reflex: CyberBot, strategic: StrategicBot) extends CyberBot:

  def this(seed: Long = 2026L) = this(
    new GreedyBot(seed + 101L),
    new ReflexBot(seed + 202L),
    new StrategicBot(seed + 303L)
  )

  override def name: String = "MajorityEnsembleBot"

  override def decide(observation: Observation): Action =
    val analysis = strategic.analyze(observation)
    val strategicVote = strategic.best(analysis)
    // Backpressure: при малому бюджеті голосування не проводимо - лише стратег.
    // Інакше на короткому горизонті два "короткозорі" голоси могли б перебити безпечне рішення,
    // а опитування ще двох ботів лише з'їдає бюджет.
    if observation.timeBudgetNanos < MajorityBot.FastPathNanos then strategicVote
    else vote(observation, analysis, strategicVote)

  private def vote(observation: Observation, analysis: List[(Action, StrategicBot.Score)], strategicVote: Action): Action =
    // Порядок = пріоритет у тай-брейку
    val ranked: List[Action] =
      List(strategicVote, reflex.decide(observation), greedy.decide(observation))

    // Safety Veto до голосування: (а) гарантоване зіткнення на t+1 (б) дії, що за графом досяжності
    // вкорочують життя (пастки t+1 -> t+2), бо зрізи t+2.. видно в observation.upcoming
    val viable = strategic.viable(analysis)
    val allowed = observation.upcoming.headOption match
      case Some(next) =>
        ranked.filter(a => Physics.isSafe(observation.hero, a, next) && viable.contains(a))
      case None => ranked

    if allowed.isEmpty then strategicVote // усі вето: довіряємо стратегу
    else
      val counts = allowed.groupBy(identity).view.mapValues(_.size).toMap
      val maxVotes = counts.values.max
      // allowed зберігає порядок пріоритету, тож find бере найпріоритетнішу з лідерів
      allowed.find(a => counts(a) == maxVotes).get

object MajorityBot:
  /** Нижче цього бюджету - швидкий шлях без голосування. */
  val FastPathNanos: Long = 200_000L
