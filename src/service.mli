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
(** [round t ~seed ~count] is a round of [count] distinct prompts chosen by
    {!Engine.pick_prompts} with [seed], or as many as the bank has if it has
    fewer. The same bank and seed always give the same round. The response holds
    prompt ids and text only, never answers. [Error msg] if the bank is empty or
    [count < 1]. *)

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

val balloons_for_tier : Tier.t -> int
(** Balloons added for a correct answer of each tier: 1 for [Sand] up to 6 for
    [Interstellar]. A placeholder until the team agrees on the final counts and
    Scoring provides them. *)
