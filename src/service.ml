(* service.ml

   Owner: Teju (primary), Meira (secondary)

   Implementation of Service. *)

type t = {
  prompts : Bank.prompt list;  (** distinct ids, in bank order *)
  entries : (string * Matcher.entry list) list;
      (** each prompt's id and its answers in the matcher's form *)
}

let entry_of_answer (a : Bank.answer) : Matcher.entry =
  { name = a.canonical; aliases = a.aliases; tier = a.tier }

let create prompts =
  let distinct =
    List.fold_left
      (fun acc (p : Bank.prompt) ->
        if List.exists (fun (q : Bank.prompt) -> q.id = p.id) acc then acc
        else p :: acc)
      [] prompts
    |> List.rev
  in
  {
    prompts = distinct;
    entries =
      List.map
        (fun (p : Bank.prompt) -> (p.id, List.map entry_of_answer p.answers))
        distinct;
  }

let prompt_count t = List.length t.prompts

let round t ~seed ~count =
  let count = min count (prompt_count t) in
  if prompt_count t = 0 then Error "The question bank has no prompts."
  else
    Result.map
      (fun picked ->
        {
          Api.prompts =
            List.map
              (fun (p : Bank.prompt) -> { Api.id = p.id; text = p.text })
              picked;
        })
      (Engine.pick_prompts ~seed ~count
         ~prompt_id:(fun (p : Bank.prompt) -> p.id)
         t.prompts)

type status =
  | Ok_200
  | Bad_request
  | Not_found

let balloons_for_tier : Tier.t -> int = function
  | Sand -> 1
  | Breeze -> 2
  | Updraft -> 3
  | JetStream -> 4
  | OneInACamillion -> 5
  | Interstellar -> 6

let error status msg = (status, Api.error_to_json msg)

(* The response for a valid request to a known prompt. *)
let judge entries (req : Api.answer_request) =
  let matched = Matcher.match_answer entries req.text in
  let outcome =
    Scoring.classify_submission ~elapsed_seconds:req.elapsed_seconds
      ~matched_tier:(Option.map (fun (e : Matcher.entry) -> e.tier) matched)
  in
  match (outcome, matched) with
  | Scoring.Correct tier, Some e ->
      Api.Matched
        {
          answer = e.name;
          tier;
          balloons = balloons_for_tier tier;
          miles = Scoring.altitude_gain outcome;
        }
  | Scoring.Timed_out, _ -> Api.Timed_out
  | Scoring.Incorrect, _ | Scoring.Correct _, None -> Api.No_match

let answer t body =
  match Yojson.Safe.from_string body with
  | exception Yojson.Json_error msg -> error Bad_request ("invalid JSON: " ^ msg)
  | json -> (
      match Api.answer_request_of_json json with
      | Error msg -> error Bad_request msg
      | Ok req -> (
          if
            (not (Float.is_finite req.elapsed_seconds))
            || req.elapsed_seconds < 0.
          then
            error Bad_request
              "elapsed_seconds must be a finite number of seconds, 0 or more"
          else
            match List.assoc_opt req.prompt_id t.entries with
            | None -> error Not_found ("unknown prompt_id: " ^ req.prompt_id)
            | Some entries ->
                (Ok_200, Api.answer_response_to_json (judge entries req))))
