(* test_answer_store.ml

   Owner: Teju

   OUnit tests for Answer_store: counting accepted answers per prompt, and
   saving and loading the counts as JSON. Expected counts and JSON were worked
   out by hand from the records each test makes. *)

open OUnit2
open Camillion

let record_all store records =
  List.fold_left
    (fun s (prompt_id, answer) -> Answer_store.record s ~prompt_id ~answer)
    store records

let sample =
  record_all Answer_store.empty
    [
      ("fruit", "Apple");
      ("fruit", "Durian");
      ("fruit", "Apple");
      ("cornell", "Olin Library");
    ]

let int_test name expected actual =
  name >:: fun _ -> assert_equal expected actual ~printer:string_of_int

let count_tests =
  [
    int_test "empty store counts 0" 0
      (Answer_store.count Answer_store.empty ~prompt_id:"fruit" ~answer:"Apple");
    int_test "empty store total 0" 0
      (Answer_store.total Answer_store.empty ~prompt_id:"fruit");
    int_test "answer given twice" 2
      (Answer_store.count sample ~prompt_id:"fruit" ~answer:"Apple");
    int_test "answer given once" 1
      (Answer_store.count sample ~prompt_id:"fruit" ~answer:"Durian");
    int_test "answer never given" 0
      (Answer_store.count sample ~prompt_id:"fruit" ~answer:"Mango");
    int_test "unknown prompt" 0
      (Answer_store.count sample ~prompt_id:"planet" ~answer:"Apple");
    int_test "total for a prompt" 3
      (Answer_store.total sample ~prompt_id:"fruit");
    int_test "prompts are counted separately" 1
      (Answer_store.total sample ~prompt_id:"cornell");
    int_test "same answer name, different prompt" 0
      (Answer_store.count sample ~prompt_id:"cornell" ~answer:"Apple");
  ]

let parse s = Yojson.Safe.from_string s

let is_error = function
  | Ok _ -> false
  | Error _ -> true

let json_tests =
  [
    ( "JSON shape, sorted" >:: fun _ ->
      assert_equal ~printer:Fun.id
        {|{"cornell":{"Olin Library":1},"fruit":{"Apple":2,"Durian":1}}|}
        (Yojson.Safe.to_string (Answer_store.to_json sample)) );
    ( "empty store is an empty object" >:: fun _ ->
      assert_equal ~printer:Fun.id "{}"
        (Yojson.Safe.to_string (Answer_store.to_json Answer_store.empty)) );
    ( "round trip keeps every count" >:: fun _ ->
      match Answer_store.of_json (Answer_store.to_json sample) with
      | Error msg -> assert_failure msg
      | Ok s ->
          assert_equal 2
            (Answer_store.count s ~prompt_id:"fruit" ~answer:"Apple");
          assert_equal 1
            (Answer_store.count s ~prompt_id:"cornell" ~answer:"Olin Library");
          assert_equal 3 (Answer_store.total s ~prompt_id:"fruit") );
    ( "loaded counts keep growing" >:: fun _ ->
      match Answer_store.of_json (parse {|{"fruit":{"Apple":5}}|}) with
      | Error msg -> assert_failure msg
      | Ok s ->
          let s = Answer_store.record s ~prompt_id:"fruit" ~answer:"Apple" in
          assert_equal 6
            (Answer_store.count s ~prompt_id:"fruit" ~answer:"Apple") );
    ( "not an object" >:: fun _ ->
      assert_bool "should be Error"
        (is_error (Answer_store.of_json (parse "[1]"))) );
    ( "answers not an object" >:: fun _ ->
      assert_bool "should be Error"
        (is_error (Answer_store.of_json (parse {|{"fruit":["Apple"]}|}))) );
    ( "negative count" >:: fun _ ->
      assert_bool "should be Error"
        (is_error (Answer_store.of_json (parse {|{"fruit":{"Apple":-1}}|}))) );
    ( "count is not a whole number" >:: fun _ ->
      assert_bool "should be Error"
        (is_error (Answer_store.of_json (parse {|{"fruit":{"Apple":"2"}}|}))) );
  ]

let suite =
  "answer store" >::: [ "count" >::: count_tests; "json" >::: json_tests ]
