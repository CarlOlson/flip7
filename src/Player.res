open Types

type t = {
  name: string,
  mutable handBitField: int,
  mutable handSize: int,
  specials: array<Card.t>,
  mutable hasSave: bool,
  mutable points: int,
  mutable status: status,
}

let make = (~name) => {
  name,
  handBitField: 0,
  handSize: 0,
  specials: [],
  hasSave: false,
  points: 0,
  status: Active,
}

let reset = t => {
  t.handBitField = 0
  t.handSize = 0
  t.specials->Util.clear
  t.points = 0
  t.status = Active
}

let hasSave = player => player.hasSave

let addCard = (t, card) =>
  switch card {
  | Card.Point(points) =>
    if (t.handBitField &&& 1 << points) > 0 {
      if t.hasSave {
        t.hasSave = false
      } else {
        t.points = 0
        t.status = Busted
      }
    } else {
      t.handBitField = t.handBitField ||| 1 << points
      t.handSize = t.handSize + 1
      t.points = t.points + points
    }
    if t.handSize >= 7 {
      t.status = Stayed
    }
  | Save => t.hasSave = true
  | Freeze =>
    t.status = Stayed
    t.specials->Array.push(card)
  | _ => t.specials->Array.push(card)
  }

let hasCard = (t, card) =>
  switch card {
  | Card.Point(points) => (t.handBitField &&& 1 << points) > 0
  | Save => t.hasSave
  | _ => t.specials->Array.includes(card)
  }

let status = t => t.status

let setStatus = (t, status) => t.status = status

let handSize = t => t.handSize

let name = t => t.name

let finalizePoints = t => {
  if t->hasCard(Times2) {
    t.points = t.points * 2
  }
  t.points = t.specials->Array.reduce(t.points, (sum, card) => sum + card->Card.value)
}

let points = t => t.points
