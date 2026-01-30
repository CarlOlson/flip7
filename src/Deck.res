open Card

let make = () => {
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

  deck
}
