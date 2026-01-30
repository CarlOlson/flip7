type t

let make: (~name: string) => t

let reset: t => unit

let hasSave: t => bool

let addCard: (t, Card.t) => unit

let hasCard: (t, Card.t) => bool

let status: t => Types.status

let setStatus: (t, Types.status) => unit

let handSize: t => int

let name: t => string

let finalizePoints: t => unit

/** Value of point cards w/o plus or times until `finalizePoints` is called. */
let points: t => int
