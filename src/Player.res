open Types

type t = {
  name: string,
  mutable cardsBitField: int,
  mutable handSize: int,
  mutable handPoints: int,
  mutable bonusPoints: int,
  mutable status: status,
}

let make = (~name) => {
  name,
  cardsBitField: 0,
  handSize: 0,
  handPoints: 0,
  bonusPoints: 0,
  status: Active,
}

let reset = t => {
  t.cardsBitField = 0
  t.handSize = 0
  t.handPoints = 0
  t.bonusPoints = 0
  t.status = Active
}

let hasSave = player => player.cardsBitField->Card.hasSave

let hasTimes2 = player => player.cardsBitField->Card.hasTimes2

let hasCard = (t, card) => (t.cardsBitField &&& card->Card.bitField) > 0

let addCard = (t, card) => {
  switch card {
  | Card.Point(points) =>
    if t.cardsBitField->Card.hasPoint(points) {
      if t->hasSave {
        t.cardsBitField = t.cardsBitField &&& ~~~Card.bitField(Save)
      } else {
        t.handPoints = 0
        t.bonusPoints = 0
        t.status = Busted
      }
    } else {
      t.handSize = t.handSize + 1
      t.handPoints = t.handPoints + points
    }
    if t.handSize >= 7 {
      t.status = Stayed
    }
  | Plus(points) => t.bonusPoints = t.bonusPoints + points
  | Freeze => t.status = Stayed
  | _ => ()
  }
  t.cardsBitField = t.cardsBitField ||| card->Card.bitField
}

let status = t => t.status

let setStatus = (t, status) => t.status = status

let handSize = t => t.handSize

let handPoints = t => t.handPoints

let bonusPoints = t => t.bonusPoints

let name = t => t.name

let finalPoints = t =>
  t.status == Busted
    ? 0
    : (t->hasTimes2 ? 2 : 1) * t.handPoints + t.bonusPoints + (t.handSize === 7 ? 15 : 0)

let finalPointsWith = (t, card) => {
  let times2 = switch card {
  | Card.Times2 => true
  | _ => t->hasTimes2
  }

  switch card {
  | Point(value) =>
    (times2 ? 2 : 1) * (t.handPoints + value) + t.bonusPoints + (t.handSize === 6 ? 15 : 0)
  | Plus(value) => (times2 ? 2 : 1) * t.handPoints + value + t.bonusPoints
  | _ => (times2 ? 2 : 1) * t.handPoints + t.bonusPoints
  }
}
