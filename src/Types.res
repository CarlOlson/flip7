exception UnexpectedActive

type action =
  | Hit
  | Stay

type status =
  | Active
  | Busted
  | Stayed

type scoreCard = {
  mutable wins: int,
  scores: array<int>,
}
