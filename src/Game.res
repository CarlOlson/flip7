open Types

type t = {
  allPlayers: array<Player.t>,
  roundPlayers: array<Player.t>,
  mutable activePlayer: option<Player.t>,
  deck: array<Card.t>,
  discardDeck: array<Card.t>,
  strategyMap: Map.t<string, Player.t => action>,
}

let make = () => {
  allPlayers: [],
  roundPlayers: [],
  activePlayer: None,
  deck: Deck.make()->Array.toShuffled,
  discardDeck: [],
  strategyMap: Map.make(),
}

let shuffle = t => {
  t.deck->Array.pushMany(t.discardDeck)
  t.deck->Array.shuffle
  t.discardDeck->Util.clear
}

let registerPlayer = (t, name, strategy) => {
  t.allPlayers->Array.push(Player.make(~name))
  t.strategyMap->Map.set(name, strategy)
  t
}

let draw = t => {
  let card = switch t.deck->Array.pop {
  | Some(card) => card
  | None =>
    t->shuffle
    t.deck->Array.pop->Option.getOrThrow
  }
  t.discardDeck->Array.push(card)
  card
}

let otherActivePlayers = t =>
  t.roundPlayers
  ->Array.filter(player => player->Player.status == Active && Some(player) !== t.activePlayer)
  ->Array.toShuffled

let process = (state, player: Player.t, action) =>
  switch action {
  | Stay => player->Player.setStatus(Stayed)
  | Hit =>
    switch state->draw {
    | Freeze =>
      let otherActivePlayers = state->otherActivePlayers
      switch otherActivePlayers[0] {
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
  t.roundPlayers->Util.clear
  t.roundPlayers->Array.pushMany(t.allPlayers->Array.toShuffled->Util.take(4))
  t.activePlayer = None
}

let roundEnd = t =>
  t.roundPlayers->Array.forEach(player =>
    switch player->Player.status {
    | Active => throw(UnexpectedActive)
    | Busted => ()
    | Stayed => player->Player.finalizePoints
    }
  )

let expectedPoints = (_t, _currentPoints) => 0
