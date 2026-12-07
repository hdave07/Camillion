(* test_bank_audit.ml

   Owner: Teju

   Checks the real question bank (every .json file in data/bank/) against the
   answer checker: every accepted answer and alternate name, typed exactly as
   the bank spells it, must be accepted as that same answer. If one fails, a
   player could give a correct answer and be told it's wrong.

   Two different answers in one prompt must also never normalize to the same
   text (for example "C" and "C++" once both became "c"), or one of them could
   never be given.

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

(* [key_collisions p] lists each pair of different answers of [p] with a name or
   alias that normalizes to the same text. *)
let key_collisions (p : Bank.prompt) =
  let seen = Hashtbl.create 64 in
  List.concat_map
    (fun (a : Bank.answer) ->
      List.filter_map
        (fun name ->
          let key = Normalizer.normalize name in
          if key = "" then None
          else
            match Hashtbl.find_opt seen key with
            | Some other when other <> a.canonical ->
                Some
                  (Printf.sprintf "%S and %S both normalize to %S" other name
                     key)
            | Some _ -> None
            | None ->
                Hashtbl.add seen key a.canonical;
                None)
        (a.canonical :: a.aliases))
    p.answers

let prompt_test (file, (p : Bank.prompt)) =
  Printf.sprintf "%s: %s" file p.id >:: fun _ ->
  match key_collisions p @ self_match_failures p with
  | [] -> ()
  | failures ->
      assert_failure
        (Printf.sprintf "%d answer(s) can't be given as written:\n  %s"
           (List.length failures)
           (String.concat "\n  " failures))

(* Every prompt needs enough answers that it isn't a short fixed list ("a color
   of the rainbow"), where guessing is too easy. *)
let min_answers = 15

let size_test (file, (p : Bank.prompt)) =
  Printf.sprintf "%s: %s has %d+ answers" file p.id min_answers >:: fun _ ->
  let n = List.length p.answers in
  if n < min_answers then
    assert_failure
      (Printf.sprintf "%s has only %d answers; a prompt needs at least %d" p.id
         n min_answers)

(* Real rounds for many seeds: always seven prompts, never two on the same
   topic. The seeds are every day of 2026 and 2027 plus 500 nine-digit challenge
   seeds, the two kinds the browser sends. *)
let round_size = 7

let rounds_test prompts =
  "real rounds: 7 prompts, no topic twice" >:: fun _ ->
  let bank = List.map snd prompts in
  let service = Service.create bank in
  let by_id id = List.find (fun (p : Bank.prompt) -> p.id = id) bank in
  let days =
    List.concat_map
      (fun year ->
        List.concat_map
          (fun month ->
            List.init 31 (fun d ->
                Engine.seed_of_date ~year ~month ~day:(d + 1)))
          (List.init 12 (fun m -> m + 1)))
      [ 2026; 2027 ]
  in
  let seeds = days @ List.init 500 (fun i -> 100_000_000 + (i * 1_799_999)) in
  List.iter
    (fun seed ->
      match Service.round service ~seed ~count:round_size with
      | Error msg -> assert_failure (Printf.sprintf "seed %d: %s" seed msg)
      | Ok r ->
          let ps =
            List.map (fun (v : Api.prompt_view) -> by_id v.id) r.prompts
          in
          assert_equal ~printer:string_of_int round_size (List.length ps);
          let topics = List.concat_map Service.topics ps in
          if List.length (List.sort_uniq compare topics) <> List.length topics
          then
            assert_failure
              (Printf.sprintf "seed %d repeats a topic: %s" seed
                 (String.concat ", "
                    (List.map (fun (p : Bank.prompt) -> p.id) ps))))
    seeds

let suite =
  let prompts = real_prompts () in
  "bank audit"
  >::: ( "the bank has prompts to check" >:: fun _ ->
         assert_bool
           "no prompts loaded from data/bank (run dune test from the repo)"
           (prompts <> []) )
       :: rounds_test prompts
       :: (List.map prompt_test prompts @ List.map size_test prompts)
