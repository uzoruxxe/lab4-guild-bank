import org.scalatest.funsuite.AnyFunSuite

class GuildBankSpec extends AnyFunSuite {

  test("Full scenario: contributions, battle tax, refund, allocation and analytics") {
    val start = GuildState.initial(castleGoal = 1000)

    val events = List(
      GuildEvent.Contribution("Aragorn", 400),
      GuildEvent.Contribution("Legolas", 250),
      GuildEvent.Contribution("Gimli", 150),
      GuildEvent.Contribution("Newbie", 100),
      GuildEvent.Refund("Newbie", 100),
      GuildEvent.BattleTax("DarkForest", 200),
      GuildEvent.Allocation("Gandalf", 300, "Siege weapon craft")
    )

    val result = GuildBank.replay(start, events)

    assert(result.isRight)
    val finalState = result.toOption.get

    assert(finalState.balance == 700)

    assert(
      finalState.top3Donators == List(
        ("Aragorn", 400),
        ("Legolas", 250),
        ("Gimli", 150)
      )
    )

    assert(finalState.progressPercent == 70.0)
  }

  test("Edge case: forbid allocation when treasury balance is insufficient (overdraft)") {
    val stateAfterDeposit = GuildBank
      .applyEvent(GuildState.initial(castleGoal = 5000), GuildEvent.Contribution("Paladin", 200))
      .toOption
      .get

    val attempt = GuildBank.applyEvent(
      stateAfterDeposit,
      GuildEvent.Allocation("Officer", 500, "Catapult craft")
    )

    assert(attempt.isLeft)
    assert(attempt.left.exists(_.contains("Недостатньо коштів")))
    assert(stateAfterDeposit.balance == 200)
  }

  test("Edge case: cannot refund more gold than player actually contributed") {
    val state = GuildBank
      .replay(
        GuildState.initial(castleGoal = 5000),
        List(
          GuildEvent.Contribution("RichGuildMaster", 1000),
          GuildEvent.Contribution("Recruit", 50)
        )
      )
      .toOption
      .get

    val invalidRefund = GuildBank.applyEvent(state, GuildEvent.Refund("Recruit", 200))

    assert(invalidRefund.isLeft)
  }
}