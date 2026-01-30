type t =
  | Point(int)
  | Plus2
  | Plus4
  | Plus6
  | Plus8
  | Plus10
  | Times2
  | Save
  | DrawThree
  | Freeze

let value = t =>
  switch t {
  | Point(value) => value
  | Plus2 => 2
  | Plus4 => 4
  | Plus6 => 6
  | Plus8 => 8
  | Plus10 => 10
  | Times2
  | Save
  | DrawThree
  | Freeze => 0
  }

let bitField = t =>
  switch t {
  | Point(value) => 1 << value
  | Plus2
  | Plus4
  | Plus6
  | Plus8
  | Plus10
  | Times2
  | Save
  | DrawThree
  | Freeze => 0
  }
