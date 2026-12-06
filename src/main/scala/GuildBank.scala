enum GuildEvent {
  case Contribution(player: String, amount: Int)
  case Allocation(officer: String, amount: Int, purpose: String)
  case BattleTax(territory: String, amount: Int)
  case Refund(player: String, amount: Int)
}

case class GuildState(
                       balance: Int,
                       donations: Map[String, Int],
                       castleGoal: Int
                     ) {
  def top3Donators: List[(String, Int)] = {
    donations.toList
      .filter((_, amount) => amount > 0)
      .sortBy((_, amount) => -amount)
      .take(3)
  }

  def progressPercent: Double = {
    if (castleGoal <= 0) 100.0
    else Math.min(100.0, (balance.toDouble / castleGoal) * 100.0)
  }
}

object GuildState {
  def initial(castleGoal: Int): GuildState = {
    GuildState(balance = 0, donations = Map.empty, castleGoal = castleGoal)
  }
}

object GuildBank {
  def applyEvent(state: GuildState, event: GuildEvent): Either[String, GuildState] = {
    event match {
      case GuildEvent.Contribution(player, amount) =>
        if (amount <= 0)
          Left("Сума внеску має бути більшою за нуль")
        else {
          val currentPlayerTotal = state.donations.getOrElse(player, 0)
          Right(
            state.copy(
              balance = state.balance + amount,
              donations = state.donations.updated(player, currentPlayerTotal + amount)
            )
          )
        }

      case GuildEvent.Allocation(officer, amount, purpose) =>
        if (amount <= 0)
          Left("Сума виділення коштів має бути більшою за нуль")
        else if (state.balance < amount)
          Left(s"Недостатньо коштів у скарбниці для '$purpose': доступно ${state.balance}, потрібно $amount")
        else
          Right(state.copy(balance = state.balance - amount))

      case GuildEvent.BattleTax(territory, amount) =>
        if (amount <= 0)
          Left("Сума податку з території має бути більшою за нуль")
        else
          Right(state.copy(balance = state.balance + amount))

      case GuildEvent.Refund(player, amount) =>
        val currentPlayerTotal = state.donations.getOrElse(player, 0)
        if (amount <= 0)
          Left("Сума повернення має бути більшою за нуль")
        else if (state.balance < amount)
          Left(s"У скарбниці недостатньо золота для повернення: доступно ${state.balance}, потрібно $amount")
        else if (currentPlayerTotal < amount)
          Left(s"Гравець $player вніс лише $currentPlayerTotal золота, неможливо повернути $amount")
        else {
          Right(
            state.copy(
              balance = state.balance - amount,
              donations = state.donations.updated(player, currentPlayerTotal - amount)
            )
          )
        }
    }
  }

  def replay(initialState: GuildState, events: List[GuildEvent]): Either[String, GuildState] = {
    events.foldLeft[Either[String, GuildState]](Right(initialState)) { (accState, event) =>
      accState.flatMap(currentState => applyEvent(currentState, event))
    }
  }
}