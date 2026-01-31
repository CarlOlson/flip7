let sum = arr => arr->Array.reduce(0, (a, b) => a + b)

@send external clear: (array<'a>, @as(0) _) => unit = "splice"

@send external truncate: (array<'a>, int) => unit = "splice"

let delete1 = (arr, elem) =>
  switch arr->Array.indexOfOpt(elem) {
  | None => ()
  | Some(index) => arr->Array.removeInPlace(index)
  }

@send external take: (array<'a>, @as(0) _, int) => array<'a> = "slice"

let swapUnsafe = (arr, i, j) => {
  let temp = arr->Array.getUnsafe(i)
  arr->Array.setUnsafe(i, arr->Array.getUnsafe(j))
  arr->Array.setUnsafe(j, temp)
}

let shuffle = arr => {
  let l = arr->Array.length
  for i in l - 1 downto 1 {
    let j = Js.Math.floor_int(Math.random() * Int.toFloat(i + 1))
    arr->swapUnsafe(i, j)
  }
}

let sample = arr => arr[Math.floor(Math.random() * Int.toFloat(arr->Array.length))->Float.toInt]
