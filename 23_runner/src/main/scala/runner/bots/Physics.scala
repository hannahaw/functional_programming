package runner.bots

import runner.*

// Правила гри як в Engine.scala
object Physics:

  // спочатку дії на своїй смузі, потім рухи
  val actionOrder: List[Action] =
    List(Action.KeepRunning, Action.Jump, Action.Duck, Action.MoveLeft, Action.MoveRight)

  // рух у стіну не пропонуємо
  def isLegal(lane: Lane, action: Action): Boolean =
    action match
      case Action.MoveLeft  => lane.left.isDefined
      case Action.MoveRight => lane.right.isDefined
      case _                => true

  val legalLeft: List[Action]   = actionOrder.filter(action => isLegal(Lane.Left, action))
  val legalCenter: List[Action] = actionOrder.filter(action => isLegal(Lane.Center, action))
  val legalRight: List[Action]  = actionOrder.filter(action => isLegal(Lane.Right, action))

  def legalActions(lane: Lane): List[Action] =
    lane match
      case Lane.Left   => legalLeft
      case Lane.Center => legalCenter
      case Lane.Right  => legalRight

  def afterAction(lane: Lane, action: Action): (Lane, Stance) =
    action match
      case Action.MoveLeft    => (lane.left.getOrElse(lane), Stance.Running)
      case Action.MoveRight   => (lane.right.getOrElse(lane), Stance.Running)
      case Action.Jump        => (lane, Stance.Jumping)
      case Action.Duck        => (lane, Stance.Ducking)
      case Action.KeepRunning => (lane, Stance.Running)

  def isSafe(slice: TunnelSlice, lane: Lane, stance: Stance): Boolean =
    stance match
      case Stance.Running => !slice.hasObstacleAt(lane, Height.Low) && !slice.hasObstacleAt(lane, Height.Mid)
      case Stance.Ducking => !slice.hasObstacleAt(lane, Height.Low)
      case Stance.Jumping => !slice.hasObstacleAt(lane, Height.High)

  def coinAt(slice: TunnelSlice, lane: Lane, height: Height): Int =
    slice.coinAt(lane, height).getOrElse(0)

  def coins(slice: TunnelSlice, lane: Lane, stance: Stance): Int =
    stance match
      case Stance.Running => coinAt(slice, lane, Height.Low) + coinAt(slice, lane, Height.Mid)
      case Stance.Ducking => coinAt(slice, lane, Height.Low)
      case Stance.Jumping => coinAt(slice, lane, Height.High)

  // перевіряємо вже нову смугу і нову стійку
  def isSafeAction(slice: TunnelSlice, lane: Lane, action: Action): Boolean =
    val (newLane, newStance) = afterAction(lane, action)
    isSafe(slice, newLane, newStance)

  def actionCoins(slice: TunnelSlice, lane: Lane, action: Action): Int =
    val (newLane, newStance) = afterAction(lane, action)
    coins(slice, newLane, newStance)

  def safeActions(slice: TunnelSlice, lane: Lane): List[Action] =
    legalActions(lane).filter(action => isSafeAction(slice, lane, action))
