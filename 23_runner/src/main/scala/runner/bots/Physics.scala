package runner.bots

import runner.*

object Physics:

  val actions: List[Action] =
    List(Action.KeepRunning, Action.Jump, Action.Duck, Action.MoveLeft, Action.MoveRight)

  def step(lane: Lane, action: Action): (Lane, Stance) = action match
    case Action.MoveLeft    => (lane.left.getOrElse(lane), Stance.Running)
    case Action.MoveRight   => (lane.right.getOrElse(lane), Stance.Running)
    case Action.Jump        => (lane, Stance.Jumping)
    case Action.Duck        => (lane, Stance.Ducking)
    case Action.KeepRunning => (lane, Stance.Running)

  def hitsWall(lane: Lane, action: Action): Boolean = action match
    case Action.MoveLeft  => lane.left.isEmpty
    case Action.MoveRight => lane.right.isEmpty
    case _                => false

  def survives(stance: Stance, lane: Lane, slice: TunnelSlice): Boolean = stance match
    case Stance.Running => !slice.hasObstacleAt(lane, Height.Low) && !slice.hasObstacleAt(lane, Height.Mid)
    case Stance.Jumping => !slice.hasObstacleAt(lane, Height.High)
    case Stance.Ducking => !slice.hasObstacleAt(lane, Height.Low)

  def coins(stance: Stance, lane: Lane, slice: TunnelSlice): Int = stance match
    case Stance.Running =>
      slice.coinAt(lane, Height.Low).getOrElse(0) + slice.coinAt(lane, Height.Mid).getOrElse(0)
    case Stance.Jumping => slice.coinAt(lane, Height.High).getOrElse(0)
    case Stance.Ducking => slice.coinAt(lane, Height.Low).getOrElse(0)

  def isSafe(hero: HeroState, action: Action, next: TunnelSlice): Boolean =
    val (lane, stance) = step(hero.lane, action)
    survives(stance, lane, next)

  def cell(lane: Lane, h: Height): Int = lane.ordinal * 3 + h.level

  final case class Prof(obstacles: Set[Int], gold: Vector[Int]):
    private def has(lane: Lane, h: Height): Boolean = obstacles.contains(cell(lane, h))
    private def coinAt(lane: Lane, h: Height): Int = gold(cell(lane, h))

    def survives(stance: Stance, lane: Lane): Boolean = stance match
      case Stance.Running => !has(lane, Height.Low) && !has(lane, Height.Mid)
      case Stance.Jumping => !has(lane, Height.High)
      case Stance.Ducking => !has(lane, Height.Low)

    def coins(stance: Stance, lane: Lane): Int = stance match
      case Stance.Running => coinAt(lane, Height.Low) + coinAt(lane, Height.Mid)
      case Stance.Jumping => coinAt(lane, Height.High)
      case Stance.Ducking => coinAt(lane, Height.Low)

  object Prof:
    def of(slice: TunnelSlice): Prof =
      val cells = for lane <- Lane.values.toVector; h <- Height.values.toVector yield (lane, h)
      val obstacles = cells.filter((lane, h) => slice.hasObstacleAt(lane, h)).map((lane, h) => cell(lane, h)).toSet
      val gold = cells.map((lane, h) => slice.coinAt(lane, h).getOrElse(0))
      Prof(obstacles, gold)
