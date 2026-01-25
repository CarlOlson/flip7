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
  hand: array<int>,
  mutable specials: array<card>,
  mutable points: int,
  strategy: player => action,
  mutable status: status,
}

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

let run = () => {
  let deck = Array.toShuffled(deck)

  let players = [
    {
      hand: [],
      specials: [],
      points: 0,
      strategy: _ => Hit,
      status: Active,
    },
  ]

  let play = () =>
    players->Array.some(player =>
      switch player.status {
      | Stayed => false
      | Busted => false
      | Active =>
        switch player.strategy(player) {
        | Hit =>
          switch deck->Array.pop {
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
          | Some(card) => player.specials->Array.push(card)
          | None => throw(DeckEmpty)
          }
        | Stay => player.status = Stayed
        }
        true
      }
    )

  while play() {
    ignore()
  }

  let player = players->Array.getUnsafe(0)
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

  player
}

let scores = []
let wins = ref(0)
for _ in 1 to 1000 {
  let player = run()
  scores->Array.push(player.points)
  if player.points > 0 {
    wins := wins.contents + 1
  }
}

let total = Int.toFloat(scores->Array.reduce(0, (a, b) => a + b))

Console.log2("total: ", total)
Console.log2("average: ", total / Int.toFloat(scores->Array.length))
Console.log2("wins: ", wins.contents)
