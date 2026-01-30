open Types

let state =
  Game.make()
  ->Game.registerPlayer("Always Hit", _ => Hit)
  ->Game.registerPlayer("Always Stay", self => self->Player.hasSave ? Hit : Stay)
  ->Game.registerPlayer("Random 60:40", self =>
    self->Player.hasSave ? Hit : Math.random() <= 0.6 ? Hit : Stay
  )
  ->Game.registerPlayer("Stay if hand >= 25", self =>
    self->Player.hasSave ? Hit : self->Player.handPoints >= 25 ? Stay : Hit
  )
  ->Game.registerPlayer("Stay if final >= 25", self =>
    self->Player.hasSave ? Hit : self->Player.finalPoints >= 25 ? Stay : Hit
  )

let _ =
  state->Game.registerPlayer("Card counting", self =>
    self->Player.hasSave
      ? Hit
      : state->Game.expectedPoints > Int.toFloat(self->Player.finalPoints)
      ? Hit
      : Stay
  )

let run = () => {
  state->Game.roundStart
  while state->Game.roundStep {
    ignore()
  }
  state->Game.roundEnd
  state
}

let timeoutMs = 1_000.
let startedAt = Date.now()
let map = Map.make()
let rounds = ref(0)
while Date.now() - startedAt < timeoutMs {
  rounds := rounds.contents + 1
  let {roundPlayers} = run()
  roundPlayers->Array.forEach(player => {
    if !(map->Map.has(player->Player.name)) {
      map->Map.set(
        player->Player.name,
        {
          wins: 0,
          scores: [],
        },
      )
    }

    switch map->Map.get(player->Player.name) {
    | None => ()
    | Some(scoreCard) =>
      scoreCard.scores->Array.push(player->Player.finalPoints)
      if player->Player.status != Busted {
        scoreCard.wins = scoreCard.wins + 1
      }
    }
  })
}

Console.log("---")
state.allPlayers->Array.forEach(player =>
  switch map->Map.get(player->Player.name) {
  | None => ()
  | Some({scores, wins}) =>
    let total = Int.toFloat(scores->Array.reduce(0, (a, b) => a + b))
    Console.log2("strategy: ", player->Player.name)
    Console.log2("total: ", total)
    Console.log2("average: ", total / Int.toFloat(scores->Array.length))
    Console.log2("wins: ", wins)
    Console.log2("win_average: ", total / Int.toFloat(wins))
    Console.log2("average_rounds_to_win: ", 200.0 / (total / Int.toFloat(scores->Array.length)))
    Console.log("---")
  }
)
Console.log2("rounds: ", rounds.contents)
