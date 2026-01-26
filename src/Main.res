exception DeckEmpty
exception UnexpectedActive

type card =
  | Point(int)
  | Plus(int)
  | Times2
  | Save
  | DrawThree
  | Freeze

type action =
  | Hit
  | Stay

type status =
  | Active
  | Busted
  | Stayed

type rec player = {
  name: string,
  hand: array<int>,
  mutable specials: array<card>,
  mutable points: int,
  strategy: player => action,
  mutable status: status,
}

type state = {
  players: array<player>,
  deck: array<card>,
}

type scoreCard = {
  mutable wins: int,
  scores: array<int>,
}

module Player = {
  type t = player

  let equal = (a, b) =>
    a.name === b.name &&
    a.hand === b.hand &&
    a.specials === b.specials &&
    a.points === b.points &&
    a.status === b.status

  let hasSave = player => player.specials->Array.includes(Save)
}

let sum = arr => arr->Array.reduce(0, (a, b) => a + b)

let deck = [
  Plus(2),
  Plus(4),
  Plus(6),
  Plus(8),
  Plus(10),
  Times2,
  Save,
  Save,
  Save,
  DrawThree,
  DrawThree,
  DrawThree,
  Freeze,
  Freeze,
  Freeze,
  Point(0),
]

for i in 1 to 12 {
  for _ in 1 to i {
    deck->Array.push(Point(i))
  }
}

let initState = () => {
  deck: Array.toShuffled(deck),
  players: [
    /* { */
    /* name: "Always Hit", */
    /* hand: [], */
    /* specials: [], */
    /* points: 0, */
    /* strategy: _ => Hit, */
    /* status: Active, */
    /* }, */
    {
      name: "Always Stay",
      hand: [],
      specials: [],
      points: 0,
      strategy: self => self->Player.hasSave ? Hit : Stay,
      status: Active,
    },
    {
      name: "Random 60:40",
      hand: [],
      specials: [],
      points: 0,
      strategy: self => self->Player.hasSave ? Hit : Math.random() <= 0.6 ? Hit : Stay,
      status: Active,
    },
    {
      name: "Stay if >= 25",
      hand: [],
      specials: [],
      points: 0,
      strategy: self => self->Player.hasSave ? Hit : self.hand->sum >= 25 ? Stay : Hit,
      status: Active,
    },
    {
      name: "Stay if multiple >= 9",
      hand: [],
      specials: [],
      points: 0,
      strategy: self =>
        self->Player.hasSave
          ? Hit
          : self.hand->Array.filter(n => n >= 9)->Array.length >= 2
          ? Stay
          : Hit,
      status: Active,
    },
  ],
}

let processHit = (state, player) =>
  switch state.deck->Array.pop {
  | Some(Point(points)) =>
    if player.hand->Array.includes(points) {
      if player.specials->Array.includes(Save) {
        player.specials = player.specials->Array.filter(card => card != Save)
      } else {
        player.status = Busted
      }
    } else {
      player.hand->Array.push(points)
      if player.hand->Array.length == 7 {
        player.status = Stayed
      }
    }
  | Some(Freeze) =>
    let otherActive =
      state.players->Array.filter(other => other.status == Active && other !== player)
    if otherActive->Array.length > 0 {
      otherActive->Array.shuffle
      (otherActive->Array.getUnsafe(0)).status = Stayed
    } else {
      player.status = Stayed
    }
  | Some(card) => player.specials->Array.push(card)
  | None => throw(DeckEmpty)
  }

let play = state =>
  state.players->Array.some(player =>
    switch player.status {
    | Stayed => false
    | Busted => false
    | Active if player.hand->Array.length == 0 =>
      state->processHit(player)
      true
    | Active =>
      switch player.strategy(player) {
      | Hit => state->processHit(player)
      | Stay => player.status = Stayed
      }
      true
    }
  )

let scoreGame = state =>
  state.players->Array.forEach(player =>
    switch player.status {
    | Active => throw(UnexpectedActive)
    | Busted => ()
    | Stayed =>
      player.points = player.hand->Array.reduce(0, (sum, points) => sum + points)
      if player.specials->Array.includes(Times2) {
        player.points = player.points * 2
      }
      player.points =
        player.specials->Array.reduce(player.points, (sum, card) =>
          switch card {
          | Plus(points) => sum + points
          | _ => sum
          }
        )
    }
  )

let run = () => {
  let state = initState()

  while state->play {
    ignore()
  }

  state->scoreGame

  state
}

let map = Map.make()
for _ in 1 to 1_000_000 {
  let {players} = run()
  players->Array.forEach(player => {
    if !(map->Map.has(player.name)) {
      map->Map.set(
        player.name,
        {
          wins: 0,
          scores: [],
        },
      )
    }

    switch map->Map.get(player.name) {
    | None => ()
    | Some(scoreCard) =>
      scoreCard.scores->Array.push(player.points)
      if player.points > 0 {
        scoreCard.wins = scoreCard.wins + 1
      }
    }
  })
}

Console.log("---")
map->Map.forEachWithKey(({scores, wins}, name) => {
  let total = Int.toFloat(scores->Array.reduce(0, (a, b) => a + b))
  Console.log2("strategy: ", name)
  Console.log2("total: ", total)
  Console.log2("average: ", total / Int.toFloat(scores->Array.length))
  Console.log2("wins: ", wins)
  Console.log2("win_average: ", total / Int.toFloat(wins))
  Console.log2("average_rounds_to_win: ", 200.0 / (total / Int.toFloat(scores->Array.length)))
  Console.log("---")
})
