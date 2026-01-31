open Types

type t = {
  allPlayers: array<Player.t>,
  mutable gamePlayers: array<Player.t>,
  mutable activePlayer: option<Player.t>,
  deck: array<Card.t>,
  mutable deckIndex: int,
  strategyMap: Map.t<string, Player.t => action>,
  gamePointsMap: Map.t<string, int>,
  mutable round: int,
}

let make = () => {
  allPlayers: [],
  gamePlayers: [],
  activePlayer: None,
  deck: Deck.make()->Array.toShuffled,
  deckIndex: 0,
  strategyMap: Map.make(),
  gamePointsMap: Map.make(),
  round: 0,
}

let gamePointsOf = (t, player) => t.gamePointsMap->Map.get(player->Player.name)->Option.getOr(0)

let shuffle = t => {
  t.deck->Util.shuffle
  t.deckIndex = 0
}

let registerPlayer = (t, name, strategy) => {
  t.allPlayers->Array.push(Player.make(~name))
  t.strategyMap->Map.set(name, strategy)
  t
}

let draw = t =>
  switch t.deck[t.deckIndex] {
  | Some(card) =>
    t.deckIndex = t.deckIndex + 1
    if t.deckIndex >= t.deck->Array.length {
      t->shuffle
    }
    card
  | None => JsError.throwWithMessage("Not Possible")
  }

let topOpponent = t => {
  let topOpponent = ref(None)
  let topPoints = ref(-1)
  t.gamePlayers->Array.forEach(player =>
    if (
      player->Player.status == Active &&
      Some(player) != t.activePlayer &&
      player->Player.finalPoints > topPoints.contents
    ) {
      topOpponent := Some(player)
      topPoints := player->Player.finalPoints
    }
  )
  topOpponent.contents
}

let process = (t, player: Player.t, action) =>
  switch action {
  | Stay => player->Player.setStatus(Stayed)
  | Hit =>
    switch t->draw {
    | Freeze =>
      switch t->topOpponent {
      | Some(otherPlayer) => otherPlayer->Player.addCard(Freeze)
      | None => player->Player.addCard(Freeze)
      }
    | card => player->Player.addCard(card)
    }
  }

let roundStart = t => {
  t.round = t.round + 1
  t.gamePlayers->Array.forEach(Player.reset)
  t.activePlayer = None
}

let roundStep = t => {
  t.gamePlayers->Array.forEach(player => {
    t.activePlayer = Some(player)
    switch player->Player.status {
    | Stayed | Busted => ()
    | Active if player->Player.handSize == 0 => t->process(player, Hit)
    | Active if t->gamePointsOf(player) + player->Player.finalPoints >= 200 =>
      t->process(player, Stay)
    | Active =>
      let strategy = t.strategyMap->Map.get(player->Player.name)->Option.getOrThrow
      t->process(player, strategy(player))
    }
  })

  t.gamePlayers->Array.some(player => player->Player.status == Active)
}

let roundEnd = t =>
  t.gamePlayers->Array.forEach(player =>
    switch player->Player.status {
    | Active => throw(UnexpectedActive)
    | Busted => ()
    | Stayed => ()
    }
  )

let gameStart = t => {
  t->shuffle
  t.round = 0
  t.gamePointsMap->Map.clear
  t.gamePlayers->Array.forEach(Player.reset)
  if t.gamePlayers->Array.isEmpty || t.allPlayers->Array.length > 4 {
    t.gamePlayers = t.allPlayers->Array.toShuffled
    t.gamePlayers->Util.truncate(4)
  } else {
    t.gamePlayers->Util.shuffle
  }
  t.activePlayer = None
}

let gameStep = t => {
  t.gamePlayers->Array.forEach(player => {
    let prevPoints = t.gamePointsMap->Map.get(player->Player.name)->Option.getOr(0)
    t.gamePointsMap->Map.set(player->Player.name, prevPoints + player->Player.finalPoints)
  })

  t.gamePointsMap->Map.values->Iterator.every(points => points < 200)
}

let gameWinner = t =>
  t.gamePlayers
  ->Array.reduce(None, (winner, player) =>
    switch winner {
    | None if t->gamePointsOf(player) >= 200 => Some(player)
    | Some(winner) if t->gamePointsOf(player) > t->gamePointsOf(winner) => Some(player)
    | _ => winner
    }
  )
  ->Option.getOrThrow

type events =
  | GameStart
  | GameEnd
  | RoundStart
  | RoundEnd

let run = (t, fn) => {
  t->gameStart
  fn(GameStart)
  while t->gameStep {
    t->roundStart
    fn(RoundStart)
    while t->roundStep {
      ignore()
    }
    t->roundEnd
    fn(RoundEnd)
  }
  fn(GameEnd)
}

let expectedPoints = (t): float =>
  switch t.activePlayer {
  | None => 0.
  | Some(player) =>
    let expected = ref(0.)
    let count = ref(0.)
    for i in t.deckIndex to t.deck->Array.length - 1 {
      count := count.contents + 1.
      let card = t.deck->Array.getUnsafe(i)

      // TODO freeze, draw three, heart
      // TODO next next draw expected
      if player->Player.hasSave || card->Card.isSpecial || !(player->Player.hasCard(card)) {
        expected := expected.contents + Int.toFloat(player->Player.finalPointsWith(card))
      }
    }
    expected.contents / count.contents
  }
