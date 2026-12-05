(* scoring.ml

   Owner: Saranya (primary), Teju (secondary)

   Implementation of Scoring.

   See docs/ARCHITECTURE.md. *)

type outcome =
  | Correct of Tier.t
  | Incorrect
  | Timed_out

let time_limit_seconds = 25.0

let miles_for_tier (tier : Tier.t) : int =
  match tier with
  | Tier.Sand -> 4
  | Tier.Breeze -> 8
  | Tier.Updraft -> 16
  | Tier.JetStream -> 32
  | Tier.OneInACamillion -> 64
  | Tier.Interstellar -> 100

let balloons_for_tier (tier : Tier.t) : int =
  match tier with
  | Tier.Sand -> 1
  | Tier.Breeze -> 2
  | Tier.Updraft -> 3
  | Tier.JetStream -> 4
  | Tier.OneInACamillion -> 5
  | Tier.Interstellar -> 6

let classify_submission ~elapsed_seconds ~matched_tier =
  match elapsed_seconds with
  | Some seconds when Float.is_finite seconds && seconds >= 0. ->
      if seconds >= time_limit_seconds then Some Timed_out
      else
        Some
          (match matched_tier with
          | Some tier -> Correct tier
          | None -> Incorrect)
  | _ -> None

let altitude_gain = function
  | Correct tier -> miles_for_tier tier
  | Incorrect | Timed_out -> 0
