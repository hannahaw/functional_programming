package runner.bots

import runner.*

class MajorityBot extends CyberBot:

  private val reflex = new ReflexBot
  private val greedy = new GreedyBot
  private val strategic = new StrategicBot

  override def name: String = "MajorityEnsembleBot"

  // b) лишаємо дії, у яких шлях не коротший за найкращий
  // (так зникають і дії без шляху ще на 2 зрізи, і глибші пастки)
  def removeTraps(safe: List[Action], plans: List[Plan], depth: Int): List[Action] =
    if depth < 3 then safe
    else
      val bestSteps = plans.map(p => p.steps).maxOption.getOrElse(0)
      val good = safe.filter(action => plans.exists(p => p.action == action && p.steps == bestSteps))
      if good.nonEmpty then good else safe

  // c) d) голосуємо тільки за дозволені дії
  def vote(allowed: List[Action], reflexVote: Action, greedyVote: Action, strategicVote: Action): Action =
    val votes = List(reflexVote, greedyVote, strategicVote)
    val majority = allowed.find(action => votes.count(v => v == action) >= 2)
    majority match
      case Some(action) => action
      case None =>
        if allowed.contains(strategicVote) then strategicVote
        else if allowed.contains(reflexVote) then reflexVote
        else allowed.head

  override def decide(observation: Observation): Action =
    observation.upcoming match
      case Nil => Action.KeepRunning
      case head :: _ =>
        // a) вето до голосування
        val safe = Physics.safeActions(head, observation.hero.lane)
        if safe.isEmpty then Action.KeepRunning // e)
        else
          // f) plans рахуємо один раз і для фільтра, і для голосу стратега
          val plans = strategic.plans(observation)
          val depth = strategic.depthFor(observation.timeBudgetNanos)
          val allowed = removeTraps(safe, plans, depth)
          vote(allowed, reflex.decide(observation), greedy.decide(observation), strategic.choose(plans))
