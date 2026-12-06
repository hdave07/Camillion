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
        (List.map Scoring.balloons_for_tier
           Tier.
             [ Sand; Breeze; Updraft; JetStream; OneInACamillion; Interstellar ])
    );
  ]

(* Prompts on the same topic: two country prompts (one group), and two
   prompts with the same text under different ids. *)
let topic_bank =
  [
    prompt "wiki-africa" "Name a country in Africa" [ answer "Chad" [] Tier.Sand ];
    prompt "wiki-asia" "Name a country in Asia" [ answer "Laos" [] Tier.Sand ];
    prompt "fruit" "Name a fruit" [ answer "Apple" [] Tier.Sand ];
    prompt "fruit-2" "  name a FRUIT! " [ answer "Pear" [] Tier.Sand ];
    prompt "bond" "Name a James Bond film" [ answer "Skyfall" [] Tier.Sand ];
  ]

let topic_service = Service.create topic_bank

let topic_round seed =
  match Service.round topic_service ~seed ~count:5 with
  | Ok r -> ids r
  | Error msg -> assert_failure msg

let both a b l = List.mem a l && List.mem b l

let round_tests =
  [
    ( "same group never in one round" >:: fun _ ->
      for seed = 1 to 200 do
        assert_bool "Africa and Asia together"
          (not (both "wiki-africa" "wiki-asia" (topic_round seed)))
      done );
    ( "same text never in one round" >:: fun _ ->
      for seed = 1 to 200 do
        assert_bool "fruit twice" (not (both "fruit" "fruit-2" (topic_round seed)))
      done );
    ( "fewer prompts when topics run out" >:: fun _ ->
      (* 5 prompts but only 3 topics: countries, fruit, Bond *)
      assert_equal ~printer:string_of_int 3 (List.length (topic_round 1)) );
    ( "topics: group and normalized text" >:: fun _ ->
      assert_equal
        ~printer:(String.concat "; ")
        [ "text: name a country in africa"; "countries" ]
        (Service.topics (List.hd topic_bank)) );
    ( "topics: no group, text only" >:: fun _ ->
      assert_equal
        ~printer:(String.concat "; ")
        [ "text: name a james bond film" ]
        (Service.topics (List.nth topic_bank 4)) );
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

(* ---------- Tiers from players' answers ---------- *)

(* Bank tiers Sand, Breeze, Updraft, JetStream, Interstellar, so the starting
   weights are 32, 16, 8, 4 and 1 (total 61), shared over Rarity's 10 imaginary
   answers. *)
let stars =
  prompt "stars" "Name a star"
    [
      answer "Sun" [] Tier.Sand;
      answer "Sirius" [] Tier.Breeze;
      answer "Vega" [] Tier.Updraft;
      answer "Rigel" [] Tier.JetStream;
      answer "Polaris" [ "North Star" ] Tier.Interstellar;
    ]

let star_service = Service.create [ stars ]

let polaris_times n =
  List.fold_left
    (fun s _ -> Answer_store.record s ~prompt_id:"stars" ~answer:"Polaris")
    Answer_store.empty (List.init n Fun.id)

(* The tier a service gives [text] for the stars prompt, answered in time. *)
let tier_of service text =
  let body =
    Printf.sprintf {|{"prompt_id":"stars","text":"%s","elapsed_seconds":3}|}
      text
  in
  match Api.answer_response_of_json (snd (Service.answer service body)) with
  | Ok (Api.Matched { tier; _ }) -> Api.tier_to_string tier
  | _ -> assert_failure ("expected a match for " ^ text)

let tier_check name service text expected =
  name >:: fun _ -> assert_equal ~printer:Fun.id expected (tier_of service text)

(* 20 players all answered Polaris, the threshold. Blended counts: Polaris 20 +
   10/61 = 20.16, Sun 320/61 = 5.25, Sirius 2.62, Vega 1.31, Rigel 0.66. Ranked
   most to least common, the 5 answers sit at percentiles 0.1, 0.3, 0.5, 0.7 and
   0.9: Sand, Breeze, Updraft, JetStream and One in a Camillion. *)
let retiered = Service.retier star_service (polaris_times 20)

let retier_tests =
  [
    ( "threshold is 20" >:: fun _ ->
      assert_equal 20 Service.min_answers_to_retier ~printer:string_of_int );
    tier_check "no answers yet: bank tier kept"
      (Service.retier star_service Answer_store.empty)
      "polaris" "interstellar";
    tier_check "19 answers: still the bank tier"
      (Service.retier star_service (polaris_times 19))
      "polaris" "interstellar";
    tier_check "everyone's answer becomes common" retiered "polaris" "sand";
    tier_check "alias gets the same new tier" retiered "north star" "sand";
    tier_check "next most common" retiered "sun" "breeze";
    tier_check "middle" retiered "sirius" "updraft";
    tier_check "fourth" retiered "vega" "jet_stream";
    tier_check "least common" retiered "rigel" "one_in_a_camillion";
    ( "new tier changes the score" >:: fun _ ->
      assert_equal ~printer:Fun.id
        {|{"result":"match","answer":"Polaris","tier":"sand","balloons":1,"miles":4}|}
        (Yojson.Safe.to_string
           (snd
              (Service.answer retiered
                 {|{"prompt_id":"stars","text":"Polaris","elapsed_seconds":3}|})))
    );
    tier_check "retiering twice does not compound"
      (Service.retier retiered (polaris_times 20))
      "polaris" "sand";
    tier_check "always starts from the bank's tiers"
      (Service.retier retiered Answer_store.empty)
      "polaris" "interstellar";
    tier_check "counts for another prompt don't matter"
      (Service.retier star_service
         (List.fold_left
            (fun s _ ->
              Answer_store.record s ~prompt_id:"fruit" ~answer:"Apple")
            Answer_store.empty (List.init 25 Fun.id)))
      "polaris" "interstellar";
  ]

let show_accepted = function
  | None -> "None"
  | Some (p, a) -> Printf.sprintf "Some (%s, %s)" p a

let accepted_check name body expected =
  name >:: fun _ ->
  assert_equal ~printer:show_accepted expected
    (Service.respond star_service body).accepted

let respond_tests =
  [
    accepted_check "match in time is recorded"
      {|{"prompt_id":"stars","text":"vega","elapsed_seconds":3}|}
      (Some ("stars", "Vega"));
    accepted_check "alias is recorded as the canonical answer"
      {|{"prompt_id":"stars","text":"north star","elapsed_seconds":3}|}
      (Some ("stars", "Polaris"));
    accepted_check "wrong answer is not recorded"
      {|{"prompt_id":"stars","text":"mars","elapsed_seconds":3}|} None;
    accepted_check "late answer is not recorded"
      {|{"prompt_id":"stars","text":"vega","elapsed_seconds":25}|} None;
    accepted_check "bad request is not recorded"
      {|{"prompt_id":"stars","text":"vega"}|} None;
    ( "respond and answer agree" >:: fun _ ->
      let body =
        {|{"prompt_id":"stars","text":"sirius","elapsed_seconds":3}|}
      in
      let r = Service.respond star_service body in
      assert_equal (Service.answer star_service body) (r.status, r.body) );
  ]

let suite =
  "service"
  >::: [
         "setup" >::: setup_tests;
         "round" >::: round_tests;
         "answer" >::: answer_tests;
         "retier" >::: retier_tests;
         "respond" >::: respond_tests;
       ]
