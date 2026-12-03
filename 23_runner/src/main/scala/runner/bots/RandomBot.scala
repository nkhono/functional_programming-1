package runner.bots

import runner.*

/**
 * Демонстраційний бот з "випадковим" вибором легальних дій.
 * Без генератора випадкових чисел і без стану: псевдовипадковість - чиста хеш-функція від (seed, distance),
 * тож на однаковому Observation бот завжди повертає ту саму дію.
 * Захищений від самогубних ударів об зовнішні стіни тунелю.
 */
class RandomBot(seed: Long = 42L) extends CyberBot:

  override def name: String = "RandomWalkerBot"

  /** Перемішування бітів (SplitMix64 finalizer) - детермінований замінник генератора. */
  private def mix(x: Long): Long =
    val a = (x ^ (x >>> 30)) * 0xbf58476d1ce4e5b9L
    val b = (a ^ (a >>> 27)) * 0x94d049bb133111ebL
    b ^ (b >>> 31)

  override def decide(observation: Observation): Action =
    val hero = observation.hero
    // Відсікаємо рухи, що ведуть до миттєвого удару об бічну стіну тунелю
    val safeLateralActions = hero.lane match
      case Lane.Left   => List(Action.KeepRunning, Action.KeepRunning, Action.Jump, Action.Duck, Action.MoveRight)
      case Lane.Right  => List(Action.KeepRunning, Action.KeepRunning, Action.Jump, Action.Duck, Action.MoveLeft)
      case Lane.Center => List(Action.KeepRunning, Action.KeepRunning, Action.Jump, Action.Duck, Action.MoveLeft, Action.MoveRight)

    val idx = java.lang.Math.floorMod(mix(seed * 31L + hero.distance), safeLateralActions.length.toLong).toInt
    safeLateralActions(idx)
