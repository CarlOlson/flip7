open Card

let make = () => {
  let deck = [
    Plus2,
    Plus4,
    Plus6,
    Plus8,
    Plus10,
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
