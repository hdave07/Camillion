(* test_alias.ml

   Owner: Harini

   OUnit tests for the scraper's Alias module. Expected aliases were worked out
   by hand from the rules in alias.ml and the matcher's documented behavior
   (normalization, and 0 typos for 1-4 characters, 1 for 5-8, 2 for 9+). The
   candidates are real Wikipedia redirect titles. *)

open OUnit2
open Scraper

(** [strings xs] is a readable form of the string list [xs]. *)
let strings (xs : string list) : string = "[" ^ String.concat "; " xs ^ "]"

(** [answers_str ps] is a readable form of the (name, aliases) pairs [ps]. *)
let answers_str (ps : (string * string list) list) : string =
  strings (List.map (fun (n, a) -> n ^ ": " ^ strings a) ps)

(** [usable title expected] is a test that [Alias.is_usable title] is
    [expected]. *)
let usable (title : string) (expected : bool) : test =
  title >:: fun _ ->
  assert_equal ~printer:string_of_bool expected (Alias.is_usable title)

let tests =
  [
    usable "Deutschland" true;
    usable "Republic of Côte d'Ivoire" true;
    usable "ISO 3166-1:CI" false;
    usable "Hey Jude (song)" false;
    usable "Element 1" false;
    usable "Take a sad song and make it better" false;
    usable "..." false;
    usable "Naija" true;
    usable "UK" true;
    usable "DRC" true;
    usable "Congo, Republic of" true;
    usable "O₂" false;
    usable "₂₆Fe" false;
    usable "O=O" false;
    usable "Miṣr" false;
    ( "word_count ignores extra spaces" >:: fun _ ->
      assert_equal ~printer:string_of_int 3 (Alias.word_count " a  b c ") );
    ( "PDF example: Ivory Coast becomes an alias of Côte d'Ivoire" >:: fun _ ->
      (* "Cote d'Ivoire" normalizes like the name; "Ivory coast" like the alias
         kept just before it; the other two are not usable. *)
      assert_equal ~printer:strings
        [ "Ivory Coast"; "Republic of Côte d'Ivoire" ]
        (Alias.aliases_for "Côte d’Ivoire"
           [
             "Ivory Coast";
             "Cote d'Ivoire";
             "ISO 3166-1:CI";
             "Ivory coast";
             "Ivory Coast (Côte d'Ivoire)";
             "Republic of Côte d'Ivoire";
           ]) );
    ( "Hey Jude: every redirect is junk or already accepted" >:: fun _ ->
      (* "hey jule" is 1 edit from "hey jude" (8 characters, so 1 typo). *)
      assert_equal ~printer:strings []
        (Alias.aliases_for "Hey Jude"
           [
             "Hey Jude";
             "Hey, Jude";
             "Hey jude";
             "Hey Jude (song)";
             "Hey Jules";
             "Take a sad song and make it better";
           ]) );
    ( "Germany keeps Deutschland, drops typos and junk" >:: fun _ ->
      (* "Germny" and "Geramny" are 1 edit from "germany" (7 characters). *)
      assert_equal ~printer:strings [ "Deutschland" ]
        (Alias.aliases_for "Germany"
           [
             "Germany";
             "ISO 3166-1:DE";
             "Deutschland";
             "Germny";
             "Geramny";
             "DEUTSCHLAND";
             "German (country)";
           ]) );
    ( "no candidates, no aliases" >:: fun _ ->
      assert_equal ~printer:strings [] (Alias.aliases_for "Germany" []) );
    ( "remove_conflicts drops an alias that is another answer's name"
    >:: fun _ ->
      assert_equal ~printer:answers_str
        [ ("Niger", []); ("Nigeria", [ "Federal Republic of Nigeria" ]) ]
        (Alias.remove_conflicts
           [
             ("Niger", [ "Nigeria" ]);
             ("Nigeria", [ "Federal Republic of Nigeria" ]);
           ]) );
    ( "remove_conflicts keeps aliases that match their own answer" >:: fun _ ->
      let answers =
        [ ("Côte d’Ivoire", [ "Ivory Coast" ]); ("Germany", [ "Deutschland" ]) ]
      in
      assert_equal ~printer:answers_str answers (Alias.remove_conflicts answers)
    );
  ]

let suite = "alias" >::: tests
