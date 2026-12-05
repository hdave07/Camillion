(* main.ml

   Owner: Teju (primary), Meira (secondary)

   Dream server. At startup it reads every .json file in data/bank/ through
   Bank (reporting any malformed entries) and the saved answer counts in
   data/answers.json, then serves the endpoints below.

   GET /api/round: a round of seven prompts (ids and text, never answers),
   picked by Engine with ?seed=<int>, or with today's date if no seed is given.

   POST /api/answer: raw text and the time taken; replies with the matched
   answer's tier, balloons and miles. Every answer accepted in time is counted
   and saved, and once a day the tiers are recomputed from those counts with
   Rarity, so scores stay the same within a day.

   It also serves the page at /, files under /static/, and the compiled front
   end (/main.js = _build/default/web/main.bc.js). The request and response
   logic lives in Service (src/service.ml), where it is tested; this file only
   does the file reading and writing and the HTTP.

   Run from the repo root with `make serve`, then open http://localhost:8080. *)

open Camillion

let bank_dir = "data/bank"

(* Prompts per round: the seven-prompt daily challenge. *)
let round_size = 7

(* Where the answer counts are saved between runs. Not committed to git. *)
let answers_file = "data/answers.json"

(* [load_file path] is the prompts in one bank file, printing each problem Bank
   reports (or a file that cannot be read at all) to standard error. *)
let load_file path =
  match Yojson.Basic.from_file path with
  | exception (Yojson.Json_error msg | Sys_error msg) ->
      Printf.eprintf "%s: skipped, could not read it: %s\n" path msg;
      []
  | json ->
      let prompts, errors = Bank.load json in
      List.iter
        (fun (e : Bank.error) ->
          Printf.eprintf "%s: %s: %s\n" path e.location e.message)
        errors;
      prompts

(* Every prompt in the .json files of [bank_dir], in file-name order. *)
let load_bank () =
  match Sys.readdir bank_dir with
  | exception Sys_error msg ->
      Printf.eprintf "Cannot open %s (run from the repo root): %s\n" bank_dir
        msg;
      exit 1
  | names ->
      Array.sort compare names;
      Array.to_list names
      |> List.filter (fun n -> Filename.check_suffix n ".json")
      |> List.concat_map (fun n -> load_file (Filename.concat bank_dir n))

(* Represents current date as a number so everyone playing on the same day gets
   the same round. *)
let today_seed () =
  let tm = Unix.localtime (Unix.time ()) in
  ((tm.tm_year + 1900) * 10000) + ((tm.tm_mon + 1) * 100) + tm.tm_mday

(* The saved answer counts, or none if the file doesn't exist yet. A file that
   can't be read is moved aside to answers.json.bad, so it isn't overwritten,
   and the server starts counting again from zero. *)
let load_store () =
  if not (Sys.file_exists answers_file) then Answer_store.empty
  else
    let fail msg =
      Printf.eprintf "%s: could not read it (%s); moved to %s.bad\n" answers_file
        msg answers_file;
      Sys.rename answers_file (answers_file ^ ".bad");
      Answer_store.empty
    in
    match Yojson.Safe.from_file answers_file with
    | exception (Yojson.Json_error msg | Sys_error msg) -> fail msg
    | json -> (
        match Answer_store.of_json json with
        | Ok store -> store
        | Error msg -> fail msg)

(* Write the counts to a temporary file and then rename it, so a crash while
   writing never leaves a half-written answers.json. *)
let save_store store =
  let tmp = answers_file ^ ".tmp" in
  match
    Yojson.Safe.to_file tmp (Answer_store.to_json store);
    Sys.rename tmp answers_file
  with
  | () -> ()
  | exception Sys_error msg ->
      Printf.eprintf "Could not save answer counts: %s\n%!" msg

(* What the server is serving right now. [service] has the tiers computed from
   [store] on [day]; a request on a later day recomputes them first. *)
type state = {
  bank : Service.t;  (** the bank as loaded, with the bank's own tiers *)
  mutable store : Answer_store.t;
  mutable service : Service.t;
  mutable day : int;
}

let refresh_if_new_day state =
  let today = today_seed () in
  if today <> state.day then (
    state.service <- Service.retier state.bank state.store;
    state.day <- today)

let reply ?status json = Dream.json ?status (Yojson.Safe.to_string json)

let round_handler state request =
  refresh_if_new_day state;
  let seed =
    match Option.bind (Dream.query request "seed") int_of_string_opt with
    | Some seed -> seed
    | None -> today_seed ()
  in
  match Service.round state.service ~seed ~count:round_size with
  | Ok round -> reply (Api.round_response_to_json round)
  | Error msg -> reply ~status:`Internal_Server_Error (Api.error_to_json msg)

let answer_handler state request =
  let open Lwt.Syntax in
  let* body = Dream.body request in
  refresh_if_new_day state;
  let r = Service.respond state.service body in
  (match r.accepted with
  | Some (prompt_id, answer) ->
      state.store <- Answer_store.record state.store ~prompt_id ~answer;
      save_store state.store
  | None -> ());
  let status =
    match r.status with
    | Service.Ok_200 -> `OK
    | Service.Bad_request -> `Bad_Request
    | Service.Not_found -> `Not_Found
  in
  reply ~status r.body

let () =
  let bank = Service.create (load_bank ()) in
  if Service.prompt_count bank = 0 then (
    Printf.eprintf "No valid prompts found in %s; not starting.\n" bank_dir;
    exit 1);
  let store = load_store () in
  let state =
    {
      bank;
      store;
      service = Service.retier bank store;
      day = today_seed ();
    }
  in
  Printf.printf "Loaded %d prompts from %s and saved answer counts from %s.\n%!"
    (Service.prompt_count bank)
    bank_dir answers_file;
  Dream.run ~port:8080 @@ Dream.logger
  @@ Dream.router
       [
         Dream.get "/" (Dream.from_filesystem "web/static" "index.html");
         Dream.get "/static/**" (Dream.static "web/static");
         Dream.get "/main.js"
           (Dream.from_filesystem "_build/default/web" "main.bc.js");
         Dream.get "/api/round" (round_handler state);
         Dream.post "/api/answer" (answer_handler state);
       ]
