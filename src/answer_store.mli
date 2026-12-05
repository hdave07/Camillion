(* answer_store.mli

   Owner: Teju (primary), Meira (secondary)

   How many times players have given each accepted answer, per prompt. The
   server records every answer that matches in time and saves these counts to a
   file, so they survive a restart; Service turns them into tiers with
   Rarity. *)

type t
(** Answer counts. Immutable: [record] returns a new store. *)

val empty : t
(** No answers recorded. *)

val record : t -> prompt_id:string -> answer:string -> t
(** [record t ~prompt_id ~answer] is [t] with one more player giving the
    canonical [answer] to prompt [prompt_id]. *)

val count : t -> prompt_id:string -> answer:string -> int
(** How many times [answer] has been given to [prompt_id]; [0] if never. *)

val total : t -> prompt_id:string -> int
(** How many answers have been recorded for [prompt_id] in all. *)

val to_json : t -> Yojson.Safe.t
(** The counts as JSON, e.g. [{"fruit": {"Apple": 3, "Durian": 1}}], prompts and
    answers in sorted order. *)

val of_json : Yojson.Safe.t -> (t, string) result
(** Inverse of {!to_json}. [Error msg] if the JSON is not an object of objects
    whose values are non-negative whole numbers. *)
