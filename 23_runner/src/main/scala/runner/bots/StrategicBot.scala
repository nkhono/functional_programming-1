package runner.bots

import runner.*
import runner.bots.StrategicBot.Score

/**
 * StrategicBot: динамічне програмування по графу досяжності (смуга x зріз).
 *
 * Оскільки стійка залежить лише від поточної дії, стан для майбутнього - це смуга.
 * Для кожного зрізу (з далекого до ближнього) рахуємо для кожної смуги пару
 * (скільки зрізів ще можна пережити, скільки монет зібрати) за всіма 5 діями.
 * Так "зв'язані пастки" t+1 -> t+2 враховуються: дія, безпечна на t+1, але що веде у глухий кут
 * на t+2 (напр. зміна смуги не дозволяє одночасно стрибнути), програє за глибиною виживання.
 * Вартість O(depth * 3 * 5), без експоненційного перебору.
 *
 * Backpressure: глибина залежить від observation.timeBudgetNanos.
 */
class StrategicBot(seed: Long = 303L) extends CyberBot:

  override def name: String = "StrategicBot"

  /**
   * Глибина пошуку за бюджетом часу: що менше часу - то коротший горизонт.
   * Мінімум 2 зрізи (t+1, t+2): DP на 2 шари коштує мікросекунди, а без t+2 бот сліпий до пасток.
   */
  private def depthFor(budgetNanos: Long): Int =
    if budgetNanos >= 5_000_000L then 9
    else if budgetNanos >= 1_000_000L then 6
    else if budgetNanos >= 400_000L then 4
    else if budgetNanos >= 150_000L then 3
    else 2

  private type Value = (Int, Int) // (виживання, монети)
  private val dead: Value = (0, 0)
  private val zero: Vector[Value] = Vector.fill(3)((0, 0))

  /**
   * Оцінка дії: (виживання, стійкість до таймауту, монети, бонус центру), порівняння лексикографічне.
   * Стійкість = 1, якщо після цієї дії навіть вимушений KeepRunning (так Engine карає таймаут)
   * на наступному тіку не вкорочує життя. Серед однаково живучих шляхів бот обирає ті, де таймаут не вбиває.
   */
  /** Оцінки всіх дій. Публічне - для розширеного вето в MajorityBot. */
  def analyze(observation: Observation): List[(Action, Score)] =
    val hero = observation.hero
    val horizon = observation.upcoming.take(depthFor(observation.timeBudgetNanos)).map(Physics.Prof.of)
    horizon match
      case Nil => List(Action.KeepRunning -> (0, 0, 0, 0))
      case head :: tail =>
        // value(lane) для зрізів після tail.head та для всього tail: згортаємо з далекого кінця
        val tail2Values: Vector[Value] = tail.drop(1).foldRight(zero)(layer)
        val tailValues: Vector[Value] = tail.headOption.fold(zero)(s => layer(s, tail2Values))

        // Стійкість важлива лише коли таймаут реальний (малий бюджет); інакше не жертвуємо монетами
        val timeoutRisk = observation.timeBudgetNanos < StrategicBot.TimeoutRiskNanos

        def robust(lane: Lane): Int = tail.headOption match
          case _ if !timeoutRisk => 1
          case None => 1
          case Some(next) =>
            val keepAlive =
              if next.survives(Stance.Running, lane) then tail2Values(lane.ordinal)._1 + 1 else 0
            if keepAlive == tailValues(lane.ordinal)._1 then 1 else 0

        Physics.actions
          .filterNot(a => Physics.hitsWall(hero.lane, a))
          .map { a =>
            val (lane, stance) = Physics.step(hero.lane, a)
            val score: Score =
              if head.survives(stance, lane) then
                val (alive, gold) = tailValues(lane.ordinal)
                (alive + 1, robust(lane), gold + head.coins(stance, lane), if lane == Lane.Center then 1 else 0)
              else (0, 0, 0, 0)
            a -> score
          }

  /** Найкраща дія з аналізу. */
  def best(scored: List[(Action, Score)]): Action = scored.maxBy(_._2)._1

  /** Дії, що не вкорочують життя і не гірші за стійкістю до таймауту (граф досяжності, не лише t+1). */
  def viable(scored: List[(Action, Score)]): Set[Action] =
    val top = scored.map(s => (s._2._1, s._2._2)).max
    scored.filter(s => (s._2._1, s._2._2) == top).map(_._1).toSet

  override def decide(observation: Observation): Action = best(analyze(observation))

  /** Один шар DP: для кожної смуги найкраща дія на цьому зрізі з урахуванням значень наступного шару. */
  private def layer(slice: Physics.Prof, next: Vector[Value]): Vector[Value] =
    Lane.values.toVector.map { lane =>
      Physics.actions.map { a =>
        val (l2, st) = Physics.step(lane, a)
        if slice.survives(st, l2) then
          val (alive, gold) = next(l2.ordinal)
          (alive + 1, gold + slice.coins(st, l2))
        else dead
      }.max
    }

object StrategicBot:
  /**
   * Оцінка дії: (виживання, стійкість до таймауту, монети, бонус центру), порівняння лексикографічне.
   */
  type Score = (Int, Int, Int, Int)

  /** Нижче цього бюджету таймаут реальний, тож бот віддає перевагу шляхам, стійким до вимушеного KeepRunning. */
  val TimeoutRiskNanos: Long = 1_000_000L
