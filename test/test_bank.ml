(* test_bank.ml

   Owner: Roma

   OUnit tests for Bank (including malformed entries).

   See docs/ARCHITECTURE.md. *)

open OUnit2
open Camillion

(** A helper for creating a valid answer in JSON format. *)
let valid_answer =
  `Assoc
    [
      ("canonical", `String "Python");
      ("aliases", `List [ `String "Python 3"; `String "Py" ]);
      ("tier", `String "Sand");
    ]

(** A helper for creating a valid prompt in JSON format. *)
let valid_prompt =
  `Assoc
    [
      ("id", `String "prompt_1");
      ("text", `String "Name a programming language");
      ("answers", `List [ valid_answer ]);
    ]

let answer_json canonical aliases =
  `Assoc
    [
      ("canonical", `String canonical);
      ("aliases", `List (List.map (fun alias -> `String alias) aliases));
      ("tier", `String "Sand");
    ]

let prompt_json ?(id = "prompt_test") ?(text = "Test question") answers =
  `Assoc
    [ ("id", `String id); ("text", `String text); ("answers", `List answers) ]

let test_parse_valid_answer _ =
  match Bank.parse_answer valid_answer with
  | Ok answer ->
      assert_equal "Python" answer.canonical;
      assert_equal [ "Python 3"; "Py" ] answer.aliases;
      assert_equal Tier.Sand answer.tier
  | Error message -> assert_failure message

let test_parse_invalid_answer _ =
  let invalid_answer =
    `Assoc
      [
        ("canonical", `String "Python");
        ("aliases", `List []);
        ("tier", `String "Unknown");
      ]
  in
  match Bank.parse_answer invalid_answer with
  | Ok _ -> assert_failure "Expected an invalid answer"
  | Error _ -> ()

let test_parse_answer_rejects_empty_values _ =
  let empty_canonical = answer_json "" [] in
  let blank_alias = answer_json "Python" [ "  " ] in
  List.iter
    (fun answer ->
      match Bank.parse_answer answer with
      | Ok _ -> assert_failure "Expected an empty answer value to be rejected"
      | Error _ -> ())
    [ empty_canonical; blank_alias ]

let test_parse_answer_rejects_duplicate_keys _ =
  let duplicate_aliases = answer_json "Python" [ "Python"; "PYTHON" ] in
  match Bank.parse_answer duplicate_aliases with
  | Ok _ -> assert_failure "Expected duplicate normalized keys to be rejected"
  | Error _ -> ()

let test_load_valid_bank _ =
  let json = `List [ valid_prompt ] in
  let prompts, errors = Bank.load json in
  assert_equal 1 (List.length prompts);
  assert_equal 0 (List.length errors)

let test_load_invalid_root _ =
  let prompts, errors = Bank.load (`String "not a list") in
  assert_equal 0 (List.length prompts);
  assert_equal 1 (List.length errors)

let test_load_keeps_valid_answers _ =
  let invalid_answer =
    `Assoc
      [
        ("canonical", `String "Java");
        ("aliases", `List []);
        ("tier", `String "Unknown");
      ]
  in
  let unique_answer = answer_json "Java" [] in
  let prompt =
    `Assoc
      [
        ("id", `String "prompt_2");
        ("text", `String "Name a programming language");
        ("answers", `List [ valid_answer; invalid_answer; unique_answer ]);
      ]
  in
  let prompts, errors = Bank.load (`List [ prompt ]) in
  assert_equal 1 (List.length prompts);
  assert_equal 2 (List.length (List.hd prompts).answers);
  assert_equal 1 (List.length errors)

let test_load_skips_duplicate_answers_and_aliases _ =
  let prompt =
    prompt_json
      [
        answer_json "Python" [ "Py" ];
        answer_json "PY" [];
        answer_json "Java" [];
      ]
  in
  let prompts, errors = Bank.load (`List [ prompt ]) in
  assert_equal 1 (List.length prompts);
  assert_equal [ "Python"; "Java" ]
    (List.map (fun answer -> answer.Bank.canonical) (List.hd prompts).answers);
  assert_equal 1 (List.length errors);
  assert_equal "prompts[0].answers[1]" (List.hd errors).Bank.location

let test_load_skips_prompt_with_no_valid_answers _ =
  let invalid_answer =
    `Assoc
      [
        ("canonical", `String "Java");
        ("aliases", `List []);
        ("tier", `String "Unknown");
      ]
  in
  let prompt =
    `Assoc
      [
        ("id", `String "prompt_3");
        ("text", `String "Name a programming language");
        ("answers", `List [ invalid_answer ]);
      ]
  in
  let prompts, errors = Bank.load (`List [ prompt ]) in
  assert_equal 0 (List.length prompts);
  assert_equal 2 (List.length errors)

let test_load_skips_prompt_missing_id _ =
  let prompt =
    `Assoc
      [
        ("text", `String "Name a programming language");
        ("answers", `List [ valid_answer ]);
      ]
  in
  let prompts, errors = Bank.load (`List [ prompt ]) in
  assert_equal 0 (List.length prompts);
  assert_equal 1 (List.length errors)

let test_load_skips_prompt_with_blank_text_or_id _ =
  let prompts_with_blank_text, text_errors =
    Bank.load (`List [ prompt_json ~text:" \t " [ valid_answer ] ])
  in
  let prompts_with_blank_id, id_errors =
    Bank.load (`List [ prompt_json ~id:"  " [ valid_answer ] ])
  in
  assert_equal 0 (List.length prompts_with_blank_text);
  assert_equal 1 (List.length text_errors);
  assert_equal 0 (List.length prompts_with_blank_id);
  assert_equal 1 (List.length id_errors)

let test_load_skips_prompt_with_empty_answers _ =
  let prompt = prompt_json [] in
  let prompts, errors = Bank.load (`List [ prompt ]) in
  assert_equal 0 (List.length prompts);
  assert_equal 1 (List.length errors)

let test_load_banks_reports_duplicate_ids_across_files _ =
  let handwritten = `List [ prompt_json ~id:"shared_id" [ valid_answer ] ] in
  let scraped =
    `List [ prompt_json ~id:"shared_id" [ answer_json "Java" [] ] ]
  in
  let prompts, errors =
    Bank.load_banks
      [ ("handwritten.json", handwritten); ("scraped.json", scraped) ]
  in
  assert_equal 2 (List.length prompts);
  assert_equal 1 (List.length errors);
  let error = List.hd errors in
  assert_equal "scraped.json" error.Bank.location;
  assert_equal
    "Duplicate prompt id \"shared_id\" found in handwritten.json and \
     scraped.json"
    error.Bank.message

let test_load_banks_allows_different_ids_across_files _ =
  let handwritten = `List [ prompt_json ~id:"fruit" [ valid_answer ] ] in
  let scraped = `List [ prompt_json ~id:"animals" [ answer_json "Java" [] ] ] in
  let prompts, errors =
    Bank.load_banks
      [ ("handwritten.json", handwritten); ("scraped.json", scraped) ]
  in
  assert_equal 2 (List.length prompts);
  assert_equal 0 (List.length errors)

let test_load_banks_reports_all_duplicate_ids _ =
  let handwritten =
    `List
      [
        prompt_json ~id:"shared_one" [ valid_answer ];
        prompt_json ~id:"shared_two" [ answer_json "Java" [] ];
      ]
  in
  let scraped =
    `List
      [
        prompt_json ~id:"shared_one" [ answer_json "Apple" [] ];
        prompt_json ~id:"shared_two" [ answer_json "Pear" [] ];
      ]
  in
  let _, errors =
    Bank.load_banks
      [ ("handwritten.json", handwritten); ("scraped.json", scraped) ]
  in
  assert_equal 2 (List.length errors);
  assert_equal
    [
      "Duplicate prompt id \"shared_one\" found in handwritten.json and \
       scraped.json";
      "Duplicate prompt id \"shared_two\" found in handwritten.json and \
       scraped.json";
    ]
    (List.map (fun error -> error.Bank.message) errors)

let test_load_banks_ignores_duplicate_ids_within_one_file _ =
  let bank =
    `List
      [
        prompt_json ~id:"same_file_id" [ valid_answer ];
        prompt_json ~id:"same_file_id" [ answer_json "Java" [] ];
      ]
  in
  let prompts, errors = Bank.load_banks [ ("handwritten.json", bank) ] in
  assert_equal 2 (List.length prompts);
  assert_equal 0 (List.length errors)

let test_load_banks_does_not_confuse_duplicate_answer_names_with_ids _ =
  let handwritten =
    `List [ prompt_json ~id:"fruit" [ answer_json "Apple" [] ] ]
  in
  let scraped =
    `List [ prompt_json ~id:"fruit_scraped" [ answer_json "Apple" [] ] ]
  in
  let _, errors =
    Bank.load_banks
      [ ("handwritten.json", handwritten); ("scraped.json", scraped) ]
  in
  assert_equal 0 (List.length errors)

let test_load_banks_accepts_empty_prompt_lists _ =
  let prompts, errors =
    Bank.load_banks
      [ ("handwritten.json", `List []); ("scraped.json", `List []) ]
  in
  assert_equal 0 (List.length prompts);
  assert_equal 0 (List.length errors)

let test_load_actual_bank_files _ =
  let handwritten_path = "../data/bank/handwritten.json" in
  let scraped_path = "../data/bank/scraped.json" in
  let handwritten_json = Yojson.Basic.from_file handwritten_path in
  let scraped_json = Yojson.Basic.from_file scraped_path in
  let handwritten_prompts, handwritten_errors = Bank.load handwritten_json in
  let scraped_prompts, scraped_errors = Bank.load scraped_json in
  let describe_errors filename errors =
    List.map
      (fun error ->
        filename ^ ":" ^ error.Bank.location ^ ": " ^ error.Bank.message)
      errors
  in
  assert_bool "both bank files should contain prompts"
    (handwritten_prompts <> [] && scraped_prompts <> []);
  let _, combined_errors =
    Bank.load_banks
      [ ("handwritten.json", handwritten_json); ("scraped.json", scraped_json) ]
  in
  let parsing_failures =
    describe_errors "handwritten.json" handwritten_errors
    @ describe_errors "scraped.json" scraped_errors
  in
  let duplicate_id_failures =
    List.filter_map
      (fun error ->
        let rendered = error.Bank.location ^ ": " ^ error.Bank.message in
        if List.mem rendered parsing_failures then None
        else Some ("cross-bank validation: " ^ error.Bank.message))
      combined_errors
  in
  let failures = parsing_failures @ duplicate_id_failures in
  assert_equal ~printer:(String.concat "\n")
    ~msg:"both banks should have no parsing errors or duplicate prompt IDs" []
    failures

let suite =
  "bank"
  >::: [
         "parse valid answer" >:: test_parse_valid_answer;
         "parse invalid answer" >:: test_parse_invalid_answer;
         "parse answer rejects empty values"
         >:: test_parse_answer_rejects_empty_values;
         "parse answer rejects duplicate keys"
         >:: test_parse_answer_rejects_duplicate_keys;
         "load valid bank" >:: test_load_valid_bank;
         "load invalid root" >:: test_load_invalid_root;
         "load keeps valid answers" >:: test_load_keeps_valid_answers;
         "load skips duplicate answers and aliases"
         >:: test_load_skips_duplicate_answers_and_aliases;
         "load skips prompt with no valid answers"
         >:: test_load_skips_prompt_with_no_valid_answers;
         "load skips prompt missing id" >:: test_load_skips_prompt_missing_id;
         "load skips prompt with blank text or id"
         >:: test_load_skips_prompt_with_blank_text_or_id;
         "load skips prompt with empty answers"
         >:: test_load_skips_prompt_with_empty_answers;
         "load banks reports duplicate IDs across files"
         >:: test_load_banks_reports_duplicate_ids_across_files;
         "load banks allows different IDs across files"
         >:: test_load_banks_allows_different_ids_across_files;
         "load banks reports all duplicate IDs"
         >:: test_load_banks_reports_all_duplicate_ids;
         "load banks ignores duplicate IDs within one file"
         >:: test_load_banks_ignores_duplicate_ids_within_one_file;
         "load banks distinguishes answer names from prompt IDs"
         >:: test_load_banks_does_not_confuse_duplicate_answer_names_with_ids;
         "load banks accepts empty prompt lists"
         >:: test_load_banks_accepts_empty_prompt_lists;
         "load actual bank files" >:: test_load_actual_bank_files;
       ]
