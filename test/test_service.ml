(* test_service.ml

   Owner: Teju

   OUnit tests for Service: building rounds from a question bank and judging
   POST /api/answer bodies. Expected JSON was worked out by hand from the miles
   table in docs/ARCHITECTURE.md (Sand 4 ... Interstellar 100), the placeholder
   balloon counts in service.mli (1 ... 6) and the 25-second limit. *)

open OUnit2
open Camillion

let answer canonical aliases tier = { Bank.canonical; aliases; tier }
let prompt id text answers = { Bank.id; text; answers }

let fruit =
  prompt "fruit" "Name a fruit"
    [
      answer "Apple" [] Tier.Sand;
      answer "Lychee" [ "Litchi" ] Tier.JetStream;
      answer "Durian" [] Tier.Interstellar;
    ]

let bank =
  [
    fruit;
    prompt "cornell" "Name a Cornell building"
      [ answer "Olin Library" [ "Olin" ] Tier.Sand ];
    prompt "planet" "Name a planet" [ answer "Mercury" [] Tier.Updraft ];
    prompt "disney" "Name a Disney movie" [ answer "Mulan" [] Tier.Breeze ];
    prompt "fruit" "Name a fruit (duplicate)" [ answer "Banana" [] Tier.Sand ];
  ]

let service = Service.create bank

let ids (r : Api.round_response) =
  List.map (fun (p : Api.prompt_view) -> p.id) r.prompts

let round_exn ~seed ~count =
  match Service.round service ~seed ~count with
  | Ok r -> r
  | Error msg -> assert_failure ("expected a round, got: " ^ msg)

let show_ids l = "[" ^ String.concat "; " l ^ "]"

let setup_tests =
  [
    ( "duplicate ids counted once" >:: fun _ ->
      assert_equal 4 (Service.prompt_count service) ~printer:string_of_int );
    ( "bank answer becomes matcher entry" >:: fun _ ->
      assert_equal
        {
          Matcher.name = "Lychee";
          aliases = [ "Litchi" ];
          tier = Tier.JetStream;
        }
        (Service.entry_of_answer (answer "Lychee" [ "Litchi" ] Tier.JetStream))
    );
    ( "balloon placeholders" >:: fun _ ->
      assert_equal [ 1; 2; 3; 4; 5; 6 ]
        (List.map Service.balloons_for_tier
           Tier.
             [ Sand; Breeze; Updraft; JetStream; OneInACamillion; Interstellar ])
    );
  ]

let round_tests =
  [
    ( "asked-for number of prompts" >:: fun _ ->
      assert_equal 3 (List.length (round_exn ~seed:7 ~count:3).prompts) );
    ( "same seed, same round" >:: fun _ ->
      assert_equal ~printer:show_ids
        (ids (round_exn ~seed:20261203 ~count:3))
        (ids (round_exn ~seed:20261203 ~count:3)) );
    ( "prompts in a round are distinct" >:: fun _ ->
      let l = ids (round_exn ~seed:5 ~count:4) in
      assert_equal 4 (List.length (List.sort_uniq compare l)) );
    ( "some other seed gives a different round" >:: fun _ ->
      let first = ids (round_exn ~seed:1 ~count:3) in
      assert_bool "every seed from 2 to 20 gave the same round"
        (List.exists
           (fun seed -> ids (round_exn ~seed ~count:3) <> first)
           (List.init 19 (fun i -> i + 2))) );
    ( "count capped at bank size" >:: fun _ ->
      assert_equal 4 (List.length (round_exn ~seed:1 ~count:10).prompts) );
    ( "prompt text comes from the bank" >:: fun _ ->
      List.iter
        (fun (p : Api.prompt_view) ->
          let b = List.find (fun (b : Bank.prompt) -> b.id = p.id) bank in
          assert_equal b.text p.text)
        (round_exn ~seed:3 ~count:4).prompts );
    ( "duplicate id keeps first prompt's text" >:: fun _ ->
      let r = round_exn ~seed:1 ~count:4 in
      let f =
        List.find (fun (p : Api.prompt_view) -> p.id = "fruit") r.prompts
      in
      assert_equal "Name a fruit" f.text );
    ( "count 0 is an error" >:: fun _ ->
      assert_bool "should be Error"
        (Result.is_error (Service.round service ~seed:1 ~count:0)) );
    ( "empty bank is an error" >:: fun _ ->
      assert_bool "should be Error"
        (Result.is_error (Service.round (Service.create []) ~seed:1 ~count:3))
    );
  ]

let show_status = function
  | Service.Ok_200 -> "200"
  | Service.Bad_request -> "400"
  | Service.Not_found -> "404"

(* [check name body status json] posts [body] and expects exactly [status] and
   the JSON text [json]. *)
let check name body status json =
  name >:: fun _ ->
  let s, j = Service.answer service body in
  assert_equal ~printer:show_status status s;
  assert_equal ~printer:(fun x -> x) json (Yojson.Safe.to_string j)

(* [status_only name body status] checks only the status: error messages are for
   people and may be reworded. *)
let status_only name body status =
  name >:: fun _ ->
  assert_equal ~printer:show_status status (fst (Service.answer service body))

let answer_tests =
  [
    check "alias, in time"
      {|{"prompt_id":"fruit","text":"litchi","elapsed_seconds":3}|}
      Service.Ok_200
      {|{"result":"match","answer":"Lychee","tier":"jet_stream","balloons":4,"miles":32}|};
    check "rarest tier just under the limit"
      {|{"prompt_id":"fruit","text":"DURIAN!","elapsed_seconds":24.9}|}
      Service.Ok_200
      {|{"result":"match","answer":"Durian","tier":"interstellar","balloons":6,"miles":100}|};
    check "time 0 is allowed"
      {|{"prompt_id":"fruit","text":"apples","elapsed_seconds":0}|}
      Service.Ok_200
      {|{"result":"match","answer":"Apple","tier":"sand","balloons":1,"miles":4}|};
    check "correct answer exactly at the limit times out"
      {|{"prompt_id":"fruit","text":"durian","elapsed_seconds":25}|}
      Service.Ok_200 {|{"result":"timed_out"}|};
    check "wrong answer after the limit times out"
      {|{"prompt_id":"fruit","text":"pear","elapsed_seconds":30.5}|}
      Service.Ok_200 {|{"result":"timed_out"}|};
    check "wrong answer in time"
      {|{"prompt_id":"fruit","text":"pear","elapsed_seconds":3}|} Service.Ok_200
      {|{"result":"no_match"}|};
    check "answer to another prompt"
      {|{"prompt_id":"fruit","text":"olin","elapsed_seconds":3}|} Service.Ok_200
      {|{"result":"no_match"}|};
    check "duplicate prompt's answers are ignored"
      {|{"prompt_id":"fruit","text":"banana","elapsed_seconds":3}|}
      Service.Ok_200 {|{"result":"no_match"}|};
    check "unknown prompt"
      {|{"prompt_id":"nope","text":"x","elapsed_seconds":3}|} Service.Not_found
      {|{"error":"unknown prompt_id: nope"}|};
    status_only "negative time"
      {|{"prompt_id":"fruit","text":"apple","elapsed_seconds":-1}|}
      Service.Bad_request;
    status_only "NaN time"
      {|{"prompt_id":"fruit","text":"apple","elapsed_seconds":NaN}|}
      Service.Bad_request;
    status_only "infinite time"
      {|{"prompt_id":"fruit","text":"apple","elapsed_seconds":Infinity}|}
      Service.Bad_request;
    status_only "missing time" {|{"prompt_id":"fruit","text":"apple"}|}
      Service.Bad_request;
    status_only "not JSON" "apple please" Service.Bad_request;
    status_only "empty body" "" Service.Bad_request;
  ]

let suite =
  "service"
  >::: [
         "setup" >::: setup_tests;
         "round" >::: round_tests;
         "answer" >::: answer_tests;
       ]
