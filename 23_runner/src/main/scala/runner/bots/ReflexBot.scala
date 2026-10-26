package runner.bots

import runner.*

/**
 * Рефлексивний бот: детермінована реакція на найближчий зріз (observation.upcoming.head).
 */
class ReflexBot(seed: Long = 202L) extends CyberBot:

  override def name: String = "ReflexBot"

  // Чи можна бігти по смузі (Running займає Low та Mid)
  private def canRun(slice: TunnelSlice, lane: Lane): Boolean =
    !slice.hasObstacleAt(lane, Height.Low) && !slice.hasObstacleAt(lane, Height.Mid)

  // Захист від виходу за тунель: MoveLeft тільки з Center/Right, MoveRight тільки з Left/Center
  private def safeMove(lane: Lane, action: Action): Action =
    (action, lane) match
      case (Action.MoveLeft, Lane.Center | Lane.Right) => Action.MoveLeft
      case (Action.MoveRight, Lane.Left | Lane.Center) => Action.MoveRight
      case (Action.MoveLeft | Action.MoveRight, _)     => Action.KeepRunning
      case (other, _)                                  => other

  // Перехід на сусідню безпечну смугу
  private def dodge(slice: TunnelSlice, lane: Lane): Action =
    val leftOk  = lane.left.exists(l => canRun(slice, l))
    val rightOk = lane.right.exists(l => canRun(slice, l))
    if leftOk then Action.MoveLeft
    else if rightOk then Action.MoveRight
    else if lane == Lane.Left then Action.MoveRight // безпечної сусідньої немає — хоча б не в стіну
    else Action.MoveLeft

  override def decide(observation: Observation): Action =
    val lane = observation.hero.lane
    val action = observation.upcoming.headOption match
      case None => Action.KeepRunning
      case Some(slice) =>
        val low  = slice.hasObstacleAt(lane, Height.Low)
        val mid  = slice.hasObstacleAt(lane, Height.Mid)
        val high = slice.hasObstacleAt(lane, Height.High)
        (low, mid, high) match
          case (false, false, false) => Action.KeepRunning
          case (true, _, true)       => dodge(slice, lane) // Low+High або глуха стіна
          case (true, _, false)      => Action.Jump        // Low (або Low+Mid)
          case (false, true, _)      => Action.Duck        // Mid (або Mid+High)
          case (false, false, true)  => Action.KeepRunning // High: Jump заборонено
    safeMove(lane, action)
