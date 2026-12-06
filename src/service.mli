(* service.mli

   Owner: Teju (primary), Meira (secondary)

   What the two endpoints do, without Dream or any IO: given the loaded question
   bank, build a round and judge an answer. The server only reads the bank
   files, calls these functions, and sends the result. Everything here can be
   tested with OUnit. *)

type t
(** A question bank ready to serve rounds and judge answers. *)

val create : Bank.prompt list -> t
(** [create prompts] prepares [prompts] for serving. If two prompts share an id,
    the first one is used. *)

val prompt_count : t -> int
(** The number of distinct prompts available. *)

val entry_of_answer : Bank.answer -> Matcher.entry
(** [entry_of_answer a] is the matcher's view of bank answer [a]: the same
    canonical name (as [name]), aliases and tier. *)

val round : t -> seed:int -> count:int -> (Api.round_response, string) result
(** [round t ~seed ~count] is a round of [count] distinct prompts, no two on the
    same topic (see {!topics}). The bank is shuffled with
    {!Engine.pick_prompts} and [seed], and prompts are taken in that order,
    skipping any that shares a topic with one already taken; if fewer than
    [count] prompts are on different topics, the round has only those. The same
    bank and seed always give the same round. The response holds prompt ids and
    text only, never answers. [Error msg] if the bank is empty or [count < 1]. *)

val topics : Bank.prompt -> string list
(** [topics p] is what [p] asks about: its normalized text, plus every topic
    group it belongs to (for example "countries" for "Name a country in
    Africa" and "Name a country in Asia"). Two prompts sharing any topic are
    never in the same round. *)

type status =
  | Ok_200
  | Bad_request  (** HTTP 400: malformed JSON, a missing field, a bad time. *)
  | Not_found  (** HTTP 404: no prompt with that id. *)

val answer : t -> string -> status * Yojson.Safe.t
(** [answer t body] handles the raw JSON body of [POST /api/answer] and returns
    the HTTP status and the JSON to send back:
    - [(Ok_200, Matched ...)] if the text matches an accepted answer within the
      time limit, with that answer's tier, miles and balloons;
    - [(Ok_200, No_match)] if it matches nothing (the player may try again);
    - [(Ok_200, Timed_out)] if [elapsed_seconds] is at or past
      {!Scoring.time_limit_seconds}, whether or not it would have matched;
    - [(Bad_request, error)] for invalid JSON, a missing or mistyped field, or
      an [elapsed_seconds] that is negative or not a finite number;
    - [(Not_found, error)] for an unknown [prompt_id].

    Errors are JSON objects of the form [{"error": "<message>"}]. *)

type reply = {
  status : status;
  body : Yojson.Safe.t;  (** the JSON to send back, as in {!answer} *)
  accepted : (string * string) option;
      (** [Some (prompt_id, canonical answer)] when the answer matched within
          the time limit, so the server can record it in an {!Answer_store.t};
          [None] otherwise. *)
}

val respond : t -> string -> reply
(** [respond t body] is {!answer} plus which answer, if any, to record. *)

val min_answers_to_retier : int
(** How many accepted answers a prompt needs (20) before player counts change
    its tiers. Below this, the counts are too few to say what is rare, so the
    bank's tiers are kept. *)

val retier : t -> Answer_store.t -> t
(** [retier t store] sets each prompt's tiers from how often players gave each
    answer, using {!Rarity}. The bank's own tiers are the starting estimate
    (each tier assumed twice as common as the next rarer one), and the player
    counts are blended on top, so an answer most players give becomes common
    even if the bank called it rare. Prompts with fewer than
    {!min_answers_to_retier} recorded answers keep the bank's tiers. Always
    starts from the bank's tiers, so calling it again with a newer store
    replaces earlier results instead of compounding them. *)
