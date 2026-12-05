(* scoring.mli

   Owner: Saranya (primary), Teju (secondary)

   Turns a tier into balloons and altitude (miles); a timed-out answer adds
   nothing.

   See docs/ARCHITECTURE.md. *)

type outcome =
  | Correct of Tier.t
  | Incorrect
  | Timed_out

val time_limit_seconds : float
val miles_for_tier : Tier.t -> int

val balloons_for_tier : Tier.t -> int
(** Returns the number of balloons awarded for a correct answer of this tier. *)

val classify_submission :
  elapsed_seconds:float option -> matched_tier:Tier.t option -> outcome option
(** Returns [None] for a missing, negative, or non-finite elapsed time. A valid
    elapsed time of 25 seconds or more returns [Some Timed_out]. *)

val altitude_gain : outcome -> int
