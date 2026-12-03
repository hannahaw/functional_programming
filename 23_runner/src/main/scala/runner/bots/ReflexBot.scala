package runner.bots

import runner.*

// дивиться тільки на upcoming.head, бере першу безпечну дію
class ReflexBot extends CyberBot:

  override def name: String = "ReflexBot"

  override def decide(observation: Observation): Action =
    observation.upcoming match
      case Nil => Action.KeepRunning
      case head :: _ =>
        val safe = Physics.safeActions(head, observation.hero.lane)
        safe.headOption.getOrElse(Action.KeepRunning)
