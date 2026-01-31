open Types

let state =
  Game.make()
  ->Game.registerPlayer("Always Hit", _ => Hit)
  ->Game.registerPlayer("Always Stay", self => self->Player.hasSave ? Hit : Stay)
  ->Game.registerPlayer("Random 60:40", self =>
    self->Player.hasSave ? Hit : Math.random() <= 0.6 ? Hit : Stay
  )
  ->Game.registerPlayer("Stay if hand >= 24", self =>
    self->Player.hasSave ? Hit : self->Player.handPoints >= 25 ? Stay : Hit
  )
  ->Game.registerPlayer("Stay if final >= 28", self =>
    self->Player.hasSave ? Hit : self->Player.finalPoints >= 28 ? Stay : Hit
  )
  ->Game.registerPlayer("Stay if combo", self =>
    self->Player.hasSave
      ? Hit
      : self->Player.finalPoints >= 28 || self->Player.handPoints >= 25
      ? Stay
      : Hit
  )

let _ =
  state
  ->Game.registerPlayer("Card counter (perfect)", self =>
    self->Player.hasSave
      ? Hit
      : state->Game.expectedPoints > Int.toFloat(self->Player.finalPoints)
      ? Hit
      : Stay
  )
  ->Game.registerPlayer("Card counter (aggressive)", self =>
    self->Player.hasSave
      ? Hit
      : state->Game.expectedPoints > Int.toFloat(self->Player.finalPoints) - 4.
      ? Hit
      : Stay
  )

let timeoutMs = 4_000.
let startedAt = Date.now()
let map = Map.make()
let roundCount = ref(0)
let gameCount = ref(0)

state.allPlayers->Array.forEach(player =>
  map->Map.set(
    player->Player.name,
    {
      gamesPlayed: 0,
      gameWins: 0,
      roundsPlayed: 0,
      roundWins: 0,
      roundPoints: [],
      roundsToWin: [],
    },
  )
)

while Date.now() - startedAt < timeoutMs {
  state->Game.run(event =>
    switch event {
    | GameStart => gameCount := gameCount.contents + 1

    | GameEnd =>
      let winner = state->Game.gameWinner
      state.gamePlayers->Array.forEach(player =>
        switch map->Map.get(player->Player.name) {
        | None => ()
        | Some(scoreCard) =>
          scoreCard.gamesPlayed = scoreCard.gamesPlayed + 1
          if player == winner {
            scoreCard.gameWins = scoreCard.gameWins + 1
            scoreCard.roundsToWin->Array.push(state.round)
          }
        }
      )

    | RoundStart => roundCount := roundCount.contents + 1

    | RoundEnd =>
      state.gamePlayers->Array.forEach(player =>
        switch map->Map.get(player->Player.name) {
        | None => ()
        | Some(scoreCard) =>
          scoreCard.roundsPlayed = scoreCard.roundsPlayed + 1
          scoreCard.roundPoints->Array.push(player->Player.finalPoints)
          if player->Player.status != Busted {
            scoreCard.roundWins = scoreCard.roundWins + 1
          }
        }
      )
    }
  )
}

Console.log("---")
state.allPlayers->Array.forEach(player =>
  switch map->Map.get(player->Player.name) {
  | None => ()
  | Some({gamesPlayed, gameWins, roundsPlayed, roundWins, roundPoints, roundsToWin}) =>
    let total = roundPoints->Util.sum->Int.toFloat
    let totalRoundsToWin = roundsToWin->Util.sum->Int.toFloat
    Console.log2("strategy: ", player->Player.name)
    Console.log2("round_average: ", total / roundsPlayed->Int.toFloat)
    Console.log2("round_wins: ", roundWins)
    Console.log2("round_win_average: ", total / roundWins->Int.toFloat)
    Console.log2("expected_rounds_to_win: ", 200.0 / (total / roundsPlayed->Int.toFloat))
    Console.log2("average_rounds_to_win", totalRoundsToWin / roundsToWin->Array.length->Int.toFloat)
    Console.log2("games_played: ", gamesPlayed)
    Console.log2("game_wins: ", gameWins)
    Console.log2("game_win_ratio: ", gameWins->Int.toFloat / gamesPlayed->Int.toFloat)

    Console.log("---")
  }
)
Console.log2("games_played: ", gameCount.contents)
Console.log2("rounds_played: ", roundCount.contents)
