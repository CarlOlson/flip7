open Types

type t = {
  allPlayers: array<Player.t>,
  mutable roundPlayers: array<Player.t>,
  mutable activePlayer: option<Player.t>,
  deck: array<Card.t>,
  mutable deckIndex: int,
  strategyMap: Map.t<string, Player.t => action>,
}

let make = () => {
  allPlayers: [],
  roundPlayers: [],
  activePlayer: None,
  deck: Deck.make()->Array.toShuffled,
  deckIndex: 0,
  strategyMap: Map.make(),
}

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
  t.roundPlayers->Array.forEach(player =>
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

let roundStep = t => {
  t.roundPlayers->Array.forEach(player => {
    t.activePlayer = Some(player)
    switch player->Player.status {
    | Stayed | Busted => ()
    | Active if player->Player.handSize == 0 => t->process(player, Hit)
    | Active =>
      let strategy = t.strategyMap->Map.get(player->Player.name)->Option.getOrThrow
      t->process(player, strategy(player))
    }
  })

  t.roundPlayers->Array.some(player => player->Player.status == Active)
}

let roundStart = t => {
  t.roundPlayers->Array.forEach(Player.reset)
  if t.roundPlayers->Array.isEmpty || t.allPlayers->Array.length > 4 {
    t.roundPlayers = t.allPlayers->Array.toShuffled
    t.roundPlayers->Util.truncate(4)
  } else {
    t.roundPlayers->Util.shuffle
  }
  t.activePlayer = None
}

let roundEnd = t =>
  t.roundPlayers->Array.forEach(player =>
    switch player->Player.status {
    | Active => throw(UnexpectedActive)
    | Busted => ()
    | Stayed => ()
    }
  )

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
      if player->Player.hasSave || !(player->Player.hasCard(card)) {
        expected := expected.contents + Int.toFloat(player->Player.finalPointsWith(card))
      }
    }
    expected.contents / count.contents
  }
