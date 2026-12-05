(* test_engine.ml

   Owner: Saranya

   OUnit tests for Engine: same seed gives the same round; prompts are distinct.

   See docs/ARCHITECTURE.md. *)

open OUnit2
open Camillion

let pick prompts =
  Engine.pick_prompts ~seed:42 ~count:3 ~prompt_id:Fun.id prompts

let test_selection _ =
  let bank = [ "a"; "b"; "a"; "c"; "d" ] in
  match pick bank with
  | Error message -> assert_failure message
  | Ok prompts ->
      assert_equal 3 (List.length prompts);
      assert_equal 3 (List.length (List.sort_uniq String.compare prompts));
      assert_equal (Ok prompts) (pick bank)

let test_too_few_prompts _ =
  match pick [ "a"; "a"; "b" ] with
  | Error _ -> ()
  | Ok _ -> assert_failure "Expected an error for fewer than three IDs"

let test_round _ =
  let submit elapsed_seconds round =
    match
      Engine.submit ~elapsed_seconds ~matched_tier:(Some Tier.Updraft) round
    with
    | Some result -> result
    | None -> assert_failure "Expected a prompt to score"
  in
  let round = Engine.start [ "a"; "b" ] in
  assert_equal (Some "a") (Engine.current_prompt round);
  let outcome, round = submit 24.9 round in
  assert_equal (Scoring.Correct Tier.Updraft) outcome;
  assert_equal 16 (Engine.altitude round);
  assert_equal (Some "b") (Engine.current_prompt round);
  let outcome, round = submit 25.0 round in
  assert_equal Scoring.Timed_out outcome;
  assert_equal 16 (Engine.altitude round);
  assert_equal None (Engine.current_prompt round);
  assert_equal None
    (Engine.submit ~elapsed_seconds:1.0 ~matched_tier:None round)

let test_wrong_answer _ =
  let round = Engine.start [ "a" ] in
  match Engine.submit ~elapsed_seconds:1.0 ~matched_tier:None round with
  | Some (Scoring.Incorrect, updated_round) ->
      assert_equal 0 (Engine.altitude updated_round)
  | _ -> assert_failure "Expected a wrong answer to score zero miles"

let test_zero_count _ =
  match Engine.pick_prompts ~seed:42 ~count:0 ~prompt_id:Fun.id [ "a" ] with
  | Error _ -> ()
  | Ok _ -> assert_failure "Expected zero prompts to be rejected"

let test_tier_miles _ =
  let cases =
    [
      (Tier.Sand, 4);
      (Tier.Breeze, 8);
      (Tier.Updraft, 16);
      (Tier.JetStream, 32);
      (Tier.OneInACamillion, 64);
      (Tier.Interstellar, 100);
    ]
  in
  List.iter
    (fun (tier, expected) ->
      assert_equal expected (Scoring.miles_for_tier tier) ~printer:string_of_int)
    cases

let test_date_seeds _ =
  let bank = [ "a"; "b"; "c"; "d"; "e"; "f" ] in
  let seed day = Engine.seed_of_date ~year:2026 ~month:12 ~day in
  assert_equal 20261205 (seed 5) ~printer:string_of_int;
  let round_for day =
    match
      Engine.pick_prompts ~seed:(seed day) ~count:3 ~prompt_id:Fun.id bank
    with
    | Ok prompts -> prompts
    | Error message -> assert_failure message
  in
  let rounds = List.map round_for [ 5; 6; 7; 8; 9 ] in
  assert_bool "Expected more than one round across five date seeds"
    (List.length (List.sort_uniq compare rounds) > 1)

let test_invalid_times _ =
  let classify elapsed_seconds =
    Scoring.classify_submission ~elapsed_seconds
      ~matched_tier:(Some Tier.Updraft)
  in
  assert_equal None (classify None) ~msg:"A missing time is invalid";
  assert_equal None (classify (Some (-1.0))) ~msg:"A negative time is invalid"

let suite =
  "engine"
  >::: [
         "repeatable selection with distinct IDs" >:: test_selection;
         "too few distinct prompts" >:: test_too_few_prompts;
         "round progression, altitude, and timeout" >:: test_round;
         "wrong answer adds zero miles" >:: test_wrong_answer;
         "zero prompt count is rejected" >:: test_zero_count;
         "all six tier mileage values" >:: test_tier_miles;
         "date seeds produce varied rounds" >:: test_date_seeds;
         "missing and negative times are rejected" >:: test_invalid_times;
       ]
