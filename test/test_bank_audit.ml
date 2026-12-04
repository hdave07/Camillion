(* test_bank_audit.ml

   Owner: Teju

   Checks the real question bank (every .json file in data/bank/) against the
   answer checker: every accepted answer and alternate name, typed exactly as
   the bank spells it, must be accepted as that same answer. If one fails, a
   player could give a correct answer and be told it's wrong.

   The expected result does not need a calculation: an answer must match itself.
   The test runs over the prompts in the bank, so new scraped or handwritten
   prompts are checked automatically. *)

open OUnit2
open Camillion

let bank_dir = "../data/bank"

(* Every prompt in the bank files, with the file it came from. Empty if the
   folder can't be read (the "has prompts" test then fails with a message,
   instead of the whole test run crashing). *)
let real_prompts () =
  match Sys.readdir bank_dir with
  | exception Sys_error _ -> []
  | names ->
      names |> Array.to_list
      |> List.filter (fun n -> Filename.check_suffix n ".json")
      |> List.sort compare
      |> List.concat_map (fun n ->
          let json = Yojson.Basic.from_file (Filename.concat bank_dir n) in
          List.map (fun p -> (n, p)) (fst (Bank.load json)))

(* [self_match_failures p] lists each name or alias of [p]'s answers that does
   not match its own answer, with what it matched instead. *)
let self_match_failures (p : Bank.prompt) =
  let entries = List.map Service.entry_of_answer p.answers in
  List.concat_map
    (fun (e : Matcher.entry) ->
      List.filter_map
        (fun key ->
          match Matcher.match_answer entries key with
          | Some found when found.name = e.name -> None
          | Some found ->
              Some (Printf.sprintf "%S matched %S instead" key found.name)
          | None -> Some (Printf.sprintf "%S matched nothing" key))
        (e.name :: e.aliases))
    entries

let prompt_test (file, (p : Bank.prompt)) =
  Printf.sprintf "%s: %s" file p.id >:: fun _ ->
  match self_match_failures p with
  | [] -> ()
  | failures ->
      assert_failure
        (Printf.sprintf "%d answer(s) can't be given as written:\n  %s"
           (List.length failures)
           (String.concat "\n  " failures))

let suite =
  let prompts = real_prompts () in
  "bank audit"
  >::: ( "the bank has prompts to check" >:: fun _ ->
         assert_bool
           "no prompts loaded from data/bank (run dune test from the repo)"
           (prompts <> []) )
       :: List.map prompt_test prompts
