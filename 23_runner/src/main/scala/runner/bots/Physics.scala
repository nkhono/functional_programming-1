package runner.bots

import runner.*

/**
 * Чиста копія фізики Engine (Core): без стану, лише функції.
 * Усі боти користуються однією моделлю переходів, тому не розходяться з Engine.
 */
object Physics:

  /** Порядок перебору дій: при рівності оцінок перемагає раніше стояща (детермінізм). */
  val actions: List[Action] =
    List(Action.KeepRunning, Action.Jump, Action.Duck, Action.MoveLeft, Action.MoveRight)

  /** Перехід Engine: зміна смуги завжди дає Running; Jump/Duck смугу не змінюють. */
  def step(lane: Lane, action: Action): (Lane, Stance) = action match
    case Action.MoveLeft    => (lane.left.getOrElse(lane), Stance.Running)
    case Action.MoveRight   => (lane.right.getOrElse(lane), Stance.Running)
    case Action.Jump        => (lane, Stance.Jumping)
    case Action.Duck        => (lane, Stance.Ducking)
    case Action.KeepRunning => (lane, Stance.Running)

  /** Дія, що впирається в стіну тунелю (марна: еквівалентна KeepRunning). */
  def hitsWall(lane: Lane, action: Action): Boolean = action match
    case Action.MoveLeft  => lane.left.isEmpty
    case Action.MoveRight => lane.right.isEmpty
    case _                => false

  /** Умови зіткнення з Engine: Low вбиває Running/Ducking, Mid - Running, High - Jumping. */
  def survives(stance: Stance, lane: Lane, slice: TunnelSlice): Boolean = stance match
    case Stance.Running => !slice.hasObstacleAt(lane, Height.Low) && !slice.hasObstacleAt(lane, Height.Mid)
    case Stance.Jumping => !slice.hasObstacleAt(lane, Height.High)
    case Stance.Ducking => !slice.hasObstacleAt(lane, Height.Low)

  /** Монети, які збирає герой у даній стійці (як в Engine). */
  def coins(stance: Stance, lane: Lane, slice: TunnelSlice): Int = stance match
    case Stance.Running =>
      slice.coinAt(lane, Height.Low).getOrElse(0) + slice.coinAt(lane, Height.Mid).getOrElse(0)
    case Stance.Jumping => slice.coinAt(lane, Height.High).getOrElse(0)
    case Stance.Ducking => slice.coinAt(lane, Height.Low).getOrElse(0)

  /** Чи переживе дія найближчий зріз (t+1). */
  def isSafe(hero: HeroState, action: Action, next: TunnelSlice): Boolean =
    val (lane, stance) = step(hero.lane, action)
    survives(stance, lane, next)

  /**
   * Компактний зріз для швидкого DP: 9 клітинок читаються з Map один раз.
   * obs  - біт (lane*3 + height) = є перешкода;
   * coin - 9 полів по 6 біт зі значеннями монет (макс. 30).
   */
  final case class Prof(obs: Int, coin: Long):
    private def has(lane: Lane, h: Height): Boolean = (obs & (1 << (lane.ordinal * 3 + h.level))) != 0
    private def gold(lane: Lane, h: Height): Int = ((coin >>> ((lane.ordinal * 3 + h.level) * 6)) & 63L).toInt

    def survives(stance: Stance, lane: Lane): Boolean = stance match
      case Stance.Running => !has(lane, Height.Low) && !has(lane, Height.Mid)
      case Stance.Jumping => !has(lane, Height.High)
      case Stance.Ducking => !has(lane, Height.Low)

    def coins(stance: Stance, lane: Lane): Int = stance match
      case Stance.Running => gold(lane, Height.Low) + gold(lane, Height.Mid)
      case Stance.Jumping => gold(lane, Height.High)
      case Stance.Ducking => gold(lane, Height.Low)

  object Prof:
    def of(slice: TunnelSlice): Prof =
      val cells = for lane <- Lane.values.toList; h <- Height.values.toList yield (lane, h)
      cells.foldLeft(Prof(0, 0L)) { case (p, (lane, h)) =>
        val idx = lane.ordinal * 3 + h.level
        slice.itemAt(lane, h) match
          case CellItem.Obstacle => p.copy(obs = p.obs | (1 << idx))
          case CellItem.Coin(v)  => p.copy(coin = p.coin | (v.toLong << (idx * 6)))
          case CellItem.Empty    => p
      }
