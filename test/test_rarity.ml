open Camillion
open OUnit2

let test_valid_blend _ =
  let answers : Rarity.answer_count list =
    [
      { answer = "Apple"; player_count = 50; prior_share = 0.7 };
      { answer = "Mango"; player_count = 10; prior_share = 0.3 };
    ]
  in
  match Rarity.blend answers with
  | Error message -> assert_failure message
  | Ok results -> (
      match results with
      | [ apple; mango ] ->
          assert_equal "Apple" apple.answer;
          assert_equal 57.0 apple.blended_count;
          assert_bool "Apple frequency should be approximately 0.8143"
            (abs_float (apple.frequency -. 0.8142857143) < 0.000001);
          assert_equal "Mango" mango.answer;
          assert_equal 13.0 mango.blended_count;
          assert_bool "Mango frequency should be approximately 0.1857"
            (abs_float (mango.frequency -. 0.1857142857) < 0.000001)
      | _ -> assert_failure "Expected two blended answers")

let test_negative_player_count _ =
  let answers : Rarity.answer_count list =
    [ { answer = "Apple"; player_count = -1; prior_share = 1.0 } ]
  in
  assert_bool "Expected an error"
    (match Rarity.blend answers with
    | Error _ -> true
    | Ok _ -> false)

let test_invalid_prior_share _ =
  let answers : Rarity.answer_count list =
    [ { answer = "Apple"; player_count = 5; prior_share = 1.2 } ]
  in
  assert_bool "Expected an error"
    (match Rarity.blend answers with
    | Error _ -> true
    | Ok _ -> false)

let test_negative_prior_share _ =
  let answers : Rarity.answer_count list =
    [ { answer = "Apple"; player_count = 5; prior_share = -0.2 } ]
  in
  assert_bool "Expected an error"
    (match Rarity.blend answers with
    | Error _ -> true
    | Ok _ -> false)

let test_prior_shares_do_not_sum_to_one _ =
  let answers : Rarity.answer_count list =
    [
      { answer = "Apple"; player_count = 5; prior_share = 0.4 };
      { answer = "Mango"; player_count = 5; prior_share = 0.4 };
    ]
  in
  assert_bool "Expected an error"
    (match Rarity.blend answers with
    | Error _ -> true
    | Ok _ -> false)

let test_empty_input _ =
  assert_bool "Expected an error"
    (match Rarity.blend [] with
    | Error _ -> true
    | Ok _ -> false)

let test_zero_views_for_one_answer _ =
  let answers : Rarity.answer_count list =
    [
      { answer = "Apple"; player_count = 5; prior_share = 1.0 };
      { answer = "Mango"; player_count = 0; prior_share = 0.0 };
    ]
  in
  assert_bool "Zero views for an individual answer should be allowed"
    (match Rarity.blend answers with
    | Ok _ -> true
    | Error _ -> false)

let test_all_zero_page_views _ =
  let answers : Rarity.answer_count list =
    [
      { answer = "Apple"; player_count = 5; prior_share = 0.0 };
      { answer = "Mango"; player_count = 0; prior_share = 0.0 };
    ]
  in
  assert_bool "Expected an error"
    (match Rarity.blend answers with
    | Error _ -> true
    | Ok _ -> false)

let test_zero_player_counts _ =
  let answers : Rarity.answer_count list =
    [
      { answer = "Apple"; player_count = 0; prior_share = 0.7 };
      { answer = "Mango"; player_count = 0; prior_share = 0.3 };
    ]
  in
  match Rarity.blend answers with
  | Error message -> assert_failure message
  | Ok results ->
      let total_frequency =
        List.fold_left
          (fun total (answer : Rarity.blended_answer) ->
            total +. answer.frequency)
          0.0 results
      in
      assert_bool "Frequencies should sum to 1"
        (abs_float (total_frequency -. 1.0) < 0.000001)

let test_assign_tiers _ =
  let answers : Rarity.blended_answer list =
    List.init 15 (fun index ->
        ({
           answer = "Answer " ^ string_of_int index;
           blended_count = float_of_int (15 - index);
           frequency = float_of_int (15 - index) /. 120.0;
         }
          : Rarity.blended_answer))
  in
  match Rarity.assign_tiers answers with
  | Error message -> assert_failure message
  | Ok results ->
      assert_equal Tier.Sand (List.nth results 0).tier;
      assert_equal Tier.Breeze (List.nth results 3).tier;
      assert_equal Tier.Updraft (List.nth results 6).tier;
      assert_equal Tier.JetStream (List.nth results 9).tier;
      assert_equal Tier.OneInACamillion (List.nth results 12).tier;
      assert_equal Tier.Interstellar (List.nth results 14).tier

let test_assign_tiers_empty _ =
  match Rarity.assign_tiers [] with
  | Error _ -> ()
  | Ok _ -> assert_failure "Expected an error for empty input"

let test_assign_tiers_ties _ =
  let answers : Rarity.blended_answer list =
    [
      { answer = "Apple"; blended_count = 10.0; frequency = 0.5 };
      { answer = "Banana"; blended_count = 10.0; frequency = 0.5 };
      { answer = "Cherry"; blended_count = 5.0; frequency = 0.25 };
    ]
  in
  match Rarity.assign_tiers answers with
  | Error message -> assert_failure message
  | Ok results ->
      assert_equal (List.nth results 0).tier (List.nth results 1).tier

let test_assign_tiers_preserves_order _ =
  let answers : Rarity.blended_answer list =
    [
      { answer = "Cherry"; blended_count = 5.0; frequency = 0.25 };
      { answer = "Apple"; blended_count = 15.0; frequency = 0.75 };
      { answer = "Banana"; blended_count = 10.0; frequency = 0.5 };
    ]
  in
  match Rarity.assign_tiers answers with
  | Error message -> assert_failure message
  | Ok results ->
      assert_equal "Cherry" (List.nth results 0).answer;
      assert_equal "Apple" (List.nth results 1).answer;
      assert_equal "Banana" (List.nth results 2).answer

let suite =
  "rarity"
  >::: [
         "valid blend" >:: test_valid_blend;
         "negative player count" >:: test_negative_player_count;
         "invalid prior share" >:: test_invalid_prior_share;
         "negative prior share" >:: test_negative_prior_share;
         "prior shares do not sum to one"
         >:: test_prior_shares_do_not_sum_to_one;
         "empty input" >:: test_empty_input;
         "zero views for one answer" >:: test_zero_views_for_one_answer;
         "all zero page views" >:: test_all_zero_page_views;
         "zero player counts" >:: test_zero_player_counts;
         "assign tiers" >:: test_assign_tiers;
         "assign tiers empty" >:: test_assign_tiers_empty;
         "assign tiers ties" >:: test_assign_tiers_ties;
         "assign tiers preserves order" >:: test_assign_tiers_preserves_order;
       ]
