(* service.ml

   Owner: Teju (primary), Meira (secondary)

   Implementation of Service. *)

type t = {
  prompts : Bank.prompt list;
      (** distinct ids, in bank order, with the bank's own tiers *)
  entries : (string * Matcher.entry list) list;
      (** each prompt's id and its answers in the matcher's form, with the tiers
          currently used for scoring *)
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

(* Prompts that ask the same kind of question. A round never has two prompts
   that share a group (no "a country in Africa" and "a country in Asia"), and
   never two prompts whose text is the same once normalized. A prompt can be in
   more than one group; one in no group only clashes on text. *)
let topic_groups =
  [
    ( "countries",
      [
        "wiki-africa";
        "wiki-europe";
        "wiki-asia";
        "wiki-north-america";
        "wiki-south-america";
        "world-capitals";
      ] );
    ( "us-states",
      [
        "wiki-us-states";
        "wiki-us-capitals";
        "wiki-state-birds";
        "wiki-state-flowers";
      ] );
    ("cities", [ "world-capitals"; "wiki-us-capitals"; "wiki-cities" ]);
    ("disney", [ "disney"; "wiki-pixar"; "disney-princesses" ]);
    ("cornell", [ "cornell"; "cornell-colleges" ]);
    ("songs", [ "wiki-beatles"; "wiki-taylor-swift" ]);
    ("produce", [ "fruit"; "green-vegetables" ]);
    ("plants", [ "flowers"; "wiki-state-flowers" ]);
    ("water", [ "wiki-rivers"; "wiki-lakes" ]);
    ("places", [ "landmarks"; "wiki-heritage-sites"; "wiki-national-parks" ]);
    ("sports-teams", [ "wiki-nba-champions"; "nfl-teams"; "mlb-teams" ]);
  ]

let topics (p : Bank.prompt) =
  ("text: " ^ Normalizer.normalize p.text)
  :: List.filter_map
       (fun (group, ids) -> if List.mem p.id ids then Some group else None)
       topic_groups

(* The first [count] prompts of [order], skipping any that shares a topic with
   one already taken. *)
let rec take_unrelated count taken = function
  | [] -> []
  | _ when count = 0 -> []
  | p :: rest ->
      let ts = topics p in
      if List.exists (fun t -> List.mem t taken) ts then
        take_unrelated count taken rest
      else p :: take_unrelated (count - 1) (ts @ taken) rest

let round t ~seed ~count =
  if prompt_count t = 0 then Error "The question bank has no prompts."
  else if count < 1 then Error "A round needs at least one prompt."
  else
    (* Shuffle the whole bank with the seed, then walk it in that order. When
       nothing clashes this is exactly Engine's first [count] picks. *)
    Result.map
      (fun order ->
        {
          Api.prompts =
            List.map
              (fun (p : Bank.prompt) -> { Api.id = p.id; text = p.text })
              (take_unrelated count [] order);
        })
      (Engine.pick_prompts ~seed ~count:(prompt_count t)
         ~prompt_id:(fun (p : Bank.prompt) -> p.id)
         t.prompts)

type status =
  | Ok_200
  | Bad_request
  | Not_found

let error status msg = (status, Api.error_to_json msg)

(* The response for a valid request to a known prompt. *)
let judge entries (req : Api.answer_request) =
  let matched = Matcher.match_answer entries req.text in
  let outcome =
    Scoring.classify_submission ~elapsed_seconds:(Some req.elapsed_seconds)
      ~matched_tier:(Option.map (fun (e : Matcher.entry) -> e.tier) matched)
  in
  match (outcome, matched) with
  | Some (Scoring.Correct tier), Some e ->
      Api.Matched
        {
          answer = e.name;
          tier;
          balloons = Scoring.balloons_for_tier tier;
          miles = Scoring.miles_for_tier tier;
        }
  | Some Scoring.Timed_out, _ -> Api.Timed_out
  | Some Scoring.Incorrect, _ | Some (Scoring.Correct _), None -> Api.No_match
  (* [answer] rejects invalid times before calling [judge], so this case only
     guards against a future caller that doesn't. *)
  | None, _ -> Api.No_match

type reply = {
  status : status;
  body : Yojson.Safe.t;
  accepted : (string * string) option;
}

let error_reply status msg =
  let status, body = error status msg in
  { status; body; accepted = None }

let respond t body =
  match Yojson.Safe.from_string body with
  | exception Yojson.Json_error msg ->
      error_reply Bad_request ("invalid JSON: " ^ msg)
  | json -> (
      match Api.answer_request_of_json json with
      | Error msg -> error_reply Bad_request msg
      | Ok req -> (
          if
            (not (Float.is_finite req.elapsed_seconds))
            || req.elapsed_seconds < 0.
          then
            error_reply Bad_request
              "elapsed_seconds must be a finite number of seconds, 0 or more"
          else
            match List.assoc_opt req.prompt_id t.entries with
            | None ->
                error_reply Not_found ("unknown prompt_id: " ^ req.prompt_id)
            | Some entries ->
                let response = judge entries req in
                let accepted =
                  match response with
                  | Api.Matched { answer; _ } -> Some (req.prompt_id, answer)
                  | Api.No_match | Api.Timed_out -> None
                in
                {
                  status = Ok_200;
                  body = Api.answer_response_to_json response;
                  accepted;
                }))

let answer t body =
  let r = respond t body in
  (r.status, r.body)

(* --- Tiers from players' answers --- *)

let min_answers_to_retier = 20

(* How common an answer of each bank tier is assumed to be before players weigh
   in: each tier twice as common as the next rarer one. *)
let tier_weight : Tier.t -> float = function
  | Sand -> 32.
  | Breeze -> 16.
  | Updraft -> 8.
  | JetStream -> 4.
  | OneInACamillion -> 2.
  | Interstellar -> 1.

(* The prompt's answers with tiers from Rarity, or [None] to keep the bank's
   tiers (too few answers recorded, or Rarity rejected the input). *)
let player_tiers store (p : Bank.prompt) =
  if Answer_store.total store ~prompt_id:p.id < min_answers_to_retier then None
  else
    let total_weight =
      List.fold_left
        (fun acc (a : Bank.answer) -> acc +. tier_weight a.tier)
        0. p.answers
    in
    let counts =
      List.map
        (fun (a : Bank.answer) ->
          {
            Rarity.answer = a.canonical;
            player_count =
              Answer_store.count store ~prompt_id:p.id ~answer:a.canonical;
            prior_share = tier_weight a.tier /. total_weight;
          })
        p.answers
    in
    match Result.bind (Rarity.blend counts) Rarity.assign_tiers with
    | Ok tiered when List.length tiered = List.length p.answers ->
        Some
          (List.map2
             (fun (a : Bank.answer) (r : Rarity.answer_with_tier) ->
               { (entry_of_answer a) with tier = r.tier })
             p.answers tiered)
    | Ok _ | Error _ -> None

let retier t store =
  {
    t with
    entries =
      List.map
        (fun (p : Bank.prompt) ->
          ( p.id,
            match player_tiers store p with
            | Some entries -> entries
            | None -> List.map entry_of_answer p.answers ))
        t.prompts;
  }
