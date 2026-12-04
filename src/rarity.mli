(* rarity.mli

   Owner: Roma (primary), Harini (secondary)

   Combines player answer counts with wikipedia page views

   See docs/ARCHITECTURE.md. *)

val wikipedia_pseudo_count : float
(** Number of imaginary player responses contributed by Wikipedia. *)

type answer_count = {
  answer : string;
  player_count : int;
  prior_share : float;
}

type blended_answer = {
  answer : string;
  blended_count : float;
  frequency : float;
}

type answer_with_tier = {
  answer : string;
  blended_count : float;
  frequency : float;
  tier : Tier.t;
}

val validate : answer_count list -> (unit, string) result
(** Validate input answer counts and Wikipedia prior shares. *)

val blend : answer_count list -> (blended_answer list, string) result
(** Blend player counts with Wikipedia prior shares. *)

val assign_tiers : blended_answer list -> (answer_with_tier list, string) result
(** Assign rarity tiers based on blended answer frequencies. *)
