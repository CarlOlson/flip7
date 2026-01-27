open Types

type t = {
  name: string,
  hand: array<int>,
  specials: array<Card.t>,
  mutable hasSave: bool,
  mutable points: int,
  mutable status: status,
}

let make = (~name) => {
  name,
  hand: [],
  specials: [],
  hasSave: false,
  points: 0,
  status: Active,
}

let reset = t => {
  t.hand->Util.clear
  t.specials->Util.clear
  t.points = 0
  t.status = Active
}

let hasSave = player => player.hasSave

let addCard = (t, card) =>
  switch card {
  | Card.Point(points) =>
    if t.hand->Array.includes(points) {
      if t.hasSave {
        t.hasSave = false
      } else {
        t.points = 0
        t.status = Busted
      }
    } else {
      t.hand->Array.push(points)
      t.points = t.points + points
    }
    if t.hand->Array.length == 7 {
      t.status = Stayed
    }
  | Save => t.hasSave = true
  | Freeze =>
    t.status = Stayed
    t.specials->Array.push(card)
  | _ => t.specials->Array.push(card)
  }
