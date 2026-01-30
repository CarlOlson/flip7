open Types

type t = {
  allPlayers: array<Player.t>,
  roundPlayers: array<Player.t>,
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

let otherActivePlayers = t =>
  t.roundPlayers->Array.filter(player =>
    player->Player.status == Active && Some(player) !== t.activePlayer
  )

let process = (state, player: Player.t, action) =>
  switch action {
  | Stay => player->Player.setStatus(Stayed)
  | Hit =>
    switch state->draw {
    | Freeze =>
      let otherActivePlayers = state->otherActivePlayers
      switch otherActivePlayers->Util.sample {
      | Some(otherPlayer) => otherPlayer->Player.addCard(Freeze)
      | None => player->Player.addCard(Freeze)
      }
    | card => player->Player.addCard(card)
    }
  }

let roundStep = t => {
  let continue = t.roundPlayers->Array.some(player => {
    t.activePlayer = Some(player)
    switch player->Player.status {
    | Stayed => false
    | Busted => false
    | Active if player->Player.handSize == 0 =>
      t->process(player, Hit)
      true
    | Active =>
      let strategy = t.strategyMap->Map.get(player->Player.name)->Option.getOrThrow
      t->process(player, strategy(player))
      true
    }
  })
  t.activePlayer = None
  continue
}

let roundStart = t => {
  t.roundPlayers->Array.forEach(Player.reset)
  if t.allPlayers->Array.length > 4 {
    t.roundPlayers->Util.clear
  } else {
    t.roundPlayers->Util.shuffle
  }
  if t.roundPlayers->Array.isEmpty {
    t.roundPlayers->Array.pushMany(t.allPlayers->Array.toShuffled->Util.take(4))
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
