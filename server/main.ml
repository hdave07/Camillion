(* main.ml

   Owner: Teju (primary), Meira (secondary)

   Dream server. At startup it reads every .json file in data/bank/ through
   Bank, reporting any malformed entries, then serves: - GET /api/round: the
   day's prompts (ids and text, never answers), picked by Engine with a
   date-based seed, or with ?seed=<int> if given - POST /api/answer: raw text
   and the time taken -> tier, balloons, miles - the page at /, files under
   /static/, and the compiled front end (/main.js =
   _build/default/web/main.bc.js). The request and response logic lives in
   Service (src/service.ml), where it is tested; this file only does the file
   reading and the HTTP.

   Run from the repo root with `make serve`, then open http://localhost:8080. *)

open Camillion

let bank_dir = "data/bank"

(* Prompts per round. *)
let round_size = 3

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

let reply ?status json = Dream.json ?status (Yojson.Safe.to_string json)

let round_handler service request =
  let seed =
    match Option.bind (Dream.query request "seed") int_of_string_opt with
    | Some seed -> seed
    | None -> today_seed ()
  in
  match Service.round service ~seed ~count:round_size with
  | Ok round -> reply (Api.round_response_to_json round)
  | Error msg -> reply ~status:`Internal_Server_Error (Api.error_to_json msg)

let answer_handler service request =
  let open Lwt.Syntax in
  let* body = Dream.body request in
  let status, json = Service.answer service body in
  let status =
    match status with
    | Service.Ok_200 -> `OK
    | Service.Bad_request -> `Bad_Request
    | Service.Not_found -> `Not_Found
  in
  reply ~status json

let () =
  let service = Service.create (load_bank ()) in
  if Service.prompt_count service = 0 then (
    Printf.eprintf "No valid prompts found in %s; not starting.\n" bank_dir;
    exit 1);
  Printf.printf "Loaded %d prompts from %s.\n%!"
    (Service.prompt_count service)
    bank_dir;
  Dream.run ~port:8080 @@ Dream.logger
  @@ Dream.router
       [
         Dream.get "/" (Dream.from_filesystem "web/static" "index.html");
         Dream.get "/static/**" (Dream.static "web/static");
         Dream.get "/main.js"
           (Dream.from_filesystem "_build/default/web" "main.bc.js");
         Dream.get "/api/round" (round_handler service);
         Dream.post "/api/answer" (answer_handler service);
       ]
