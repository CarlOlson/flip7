let sum = arr => arr->Array.reduce(0, (a, b) => a + b)

@send external clear: (array<'a>, @as(0) _) => unit = "splice"

let delete1 = (arr, elem) =>
  switch arr->Array.indexOfOpt(elem) {
  | None => ()
  | Some(index) => arr->Array.removeInPlace(index)
  }

@send external take: (array<'a>, @as(0) _, int) => array<'a> = "slice"
