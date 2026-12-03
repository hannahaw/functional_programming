package runner.bots

import runner.*

// серед безпечних дій на upcoming.head бере ту, де більше монет
class GreedyBot extends CyberBot:

  override def name: String = "GreedyBot"

  override def decide(observation: Observation): Action =
    observation.upcoming match
      case Nil => Action.KeepRunning
      case head :: _ =>
        val lane = observation.hero.lane
        val safe = Physics.safeActions(head, lane)
        if safe.isEmpty then Action.KeepRunning
        else safe.maxBy(action => Physics.actionCoins(head, lane, action)) // при рівності перша
