exception UnexpectedActive

type action =
  | @as(0) Hit
  | @as(1) Stay

type status =
  | @as(0) Active
  | @as(1) Busted
  | @as(2) Stayed

type scoreCard = {
  mutable wins: int,
  scores: array<int>,
}
