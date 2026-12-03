package runner.bots

import runner.*

// steps - скільки зрізів поспіль виживаємо, coins - скільки монет на цьому шляху
case class Plan(action: Action, steps: Int, coins: Int)

class StrategicBot extends CyberBot:

  override def name: String = "StrategicBot"

  // пороги в нс, підібрані замірами в Engine (Future + Await самі беруть ~50-150 мкс)
  val BudgetDepth8: Long = 10_000_000L
  val BudgetDepth6: Long = 2_000_000L
  val BudgetDepth5: Long = 1_000_000L
  val BudgetDepth4: Long = 500_000L
  val BudgetDepth3: Long = 250_000L

  def depthFor(budgetNanos: Long): Int =
    if budgetNanos >= BudgetDepth8 then 8
    else if budgetNanos >= BudgetDepth6 then 6
    else if budgetNanos >= BudgetDepth5 then 5
    else if budgetNanos >= BudgetDepth4 then 4
    else if budgetNanos >= BudgetDepth3 then 3
    else 1 // дуже мало часу - тільки перевірка head, як у ReflexBot

  // спочатку виживання, потім монети
  def isBetter(aSteps: Int, aCoins: Int, bSteps: Int, bCoins: Int): Boolean =
    if aSteps != bSteps then aSteps > bSteps
    else aCoins > bCoins

  // найбільше монет серед безпечних дій у смугу newLane, None - туди не пройти
  def coinsToLane(safe: List[Action], slice: TunnelSlice, lane: Lane, newLane: Lane): Option[Int] =
    safe
      .filter(action => Physics.afterAction(lane, action)._1 == newLane)
      .map(action => Physics.actionCoins(slice, lane, action))
      .maxOption

  // стійка не обмежує наступну дію, тому далі все залежить тільки від смуги:
  // рекурсія одна на смугу, а не на кожну дію
  def search(lane: Lane, slices: List[TunnelSlice], depth: Int): (Int, Int) =
    if depth <= 0 then (0, 0)
    else
      slices match
        case Nil => (0, 0)
        case slice :: rest =>
          val safe = Physics.safeActions(slice, lane)
          val nextLanes = lane :: lane.left.toList ::: lane.right.toList
          val results = nextLanes.flatMap { newLane =>
            coinsToLane(safe, slice, lane, newLane) match
              case None => None
              case Some(nowCoins) =>
                val (steps, coins) = search(newLane, rest, depth - 1)
                Some((steps + 1, nowCoins + coins))
          }
          // якщо results порожній, цей зріз не пройти - (0, 0)
          results.foldLeft((0, 0)) { (best, next) =>
            if isBetter(next._1, next._2, best._1, best._2) then next else best
          }

  def plans(observation: Observation): List[Plan] =
    val lane = observation.hero.lane
    val depth = depthFor(observation.timeBudgetNanos)
    observation.upcoming match
      case Nil => Nil
      case head :: rest =>
        Physics.safeActions(head, lane).map { action =>
          val (newLane, newStance) = Physics.afterAction(lane, action)
          val (steps, coins) = search(newLane, rest, depth - 1)
          Plan(action, steps + 1, Physics.coins(head, newLane, newStance) + coins)
        }

  // при рівності лишається перша дія
  def choose(plans: List[Plan]): Action =
    plans match
      case Nil => Action.KeepRunning
      case first :: others =>
        val best = others.foldLeft(first) { (best, next) =>
          if isBetter(next.steps, next.coins, best.steps, best.coins) then next else best
        }
        best.action

  override def decide(observation: Observation): Action =
    choose(plans(observation))
