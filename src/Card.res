type t =
  | @as(1) Point(int)
  | @as(2) Plus(int)
  | @as(3) Times2
  | @as(4) Save
  | @as(5) DrawThree
  | @as(6) Freeze

let value = t =>
  switch t {
  | Point(value) => value
  | Plus(value) => value
  | Times2
  | Save
  | DrawThree
  | Freeze => 0
  }

let bitField = t =>
  switch t {
  | Point(value) => 1 << value
  | Plus(2) => 1 << 13
  | Plus(4) => 1 << 14
  | Plus(6) => 1 << 15
  | Plus(8) => 1 << 16
  | Plus(10) => 1 << 17
  | Times2 => 1 << 18
  | Save => 1 << 19
  | DrawThree => 1 << 20
  | Freeze => 1 << 21
  | Plus(_) => JsError.throwWithMessage("Impossible")
  }

let isSpecial = t =>
  switch t {
  | Point(_) => false
  | _ => true
  }

let hasPoint = (t, n) => (t &&& Point(n)->bitField) > 0

let hasPlus = (t, n) => (t &&& Plus(n)->bitField) > 0

let hasSave = t => (t &&& Save->bitField) > 0

let hasTimes2 = t => (t &&& Times2->bitField) > 0

let hasDrawThree = t => (t &&& DrawThree->bitField) > 0

let hasFreeze = t => (t &&& Freeze->bitField) > 0
