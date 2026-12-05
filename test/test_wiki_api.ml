(* test_wiki_api.ml

   Owner: Harini

   OUnit tests for the pure parts of the scraper's Wiki_api module: splitting
   titles into batches, and reading small hand-written MediaWiki redirects API
   responses shaped like the real ones (formatversion=2). Expected values were
   worked out by hand from each input. *)

open OUnit2
open Scraper

(** [ints xs] is a readable form of the int list [xs] for failure messages. *)
let ints (xs : int list) : string =
  "[" ^ String.concat "; " (List.map string_of_int xs) ^ "]"

(** [int_lists xss] is a readable form of [xss] for failure messages. *)
let int_lists (xss : int list list) : string =
  "[" ^ String.concat "; " (List.map ints xss) ^ "]"

(** [strings xs] is a readable form of the string list [xs]. *)
let strings (xs : string list) : string = "[" ^ String.concat "; " xs ^ "]"

(** [string_pairs ps] is a readable form of the pairs [ps]. *)
let string_pairs (ps : (string * string) list) : string =
  strings (List.map (fun (a, b) -> a ^ " -> " ^ b) ps)

(** [response] is one redirects API response for the titles "Ivory_Coast" and
    "Hey Jude": the first is normalized (underscore to space), "Hey Jude" has no
    redirects listed, and a ["continue"] object says more results remain. *)
let response =
  {|{
  "continue": { "rdcontinue": "123|456", "continue": "||" },
  "query": {
    "normalized": [ { "fromencoded": false, "from": "Ivory_Coast", "to": "Ivory Coast" } ],
    "redirects": [ { "from": "Cote dIvoire", "to": "Ivory Coast" } ],
    "pages": [
      { "pageid": 1, "ns": 0, "title": "Ivory Coast",
        "redirects": [ { "pageid": 2, "ns": 0, "title": "Côte d'Ivoire" },
                       { "pageid": 3, "ns": 0, "title": "ISO 3166-1:CI" } ] },
      { "pageid": 4, "ns": 0, "title": "Hey Jude" }
    ]
  }
}|}

(** [last_response] is a final response (no ["continue"]) listing one more
    redirect for "Ivory Coast", as the API does after a continue. *)
let last_response =
  {|{ "query": { "pages": [
      { "pageid": 1, "ns": 0, "title": "Ivory Coast",
        "redirects": [ { "pageid": 5, "ns": 0, "title": "Republic of Ivory Coast" } ] }
  ] } }|}

(** [read body] is the [redirect_info] and continue parameters in [body]. Fails
    the test if [body] cannot be read. *)
let read (body : string) :
    Wiki_api.redirect_info * (string * string) list option =
  match Wiki_api.read_response body with
  | Ok result -> result
  | Error msg -> assert_failure msg

(** [info_of_both] is what the two responses say together, as [fetch_redirects]
    would combine them. *)
let info_of_both () : Wiki_api.redirect_info =
  let first, _ = read response in
  let second, _ = read last_response in
  Wiki_api.combine first second

let tests =
  [
    ( "split_at takes the first n" >:: fun _ ->
      assert_equal ([ 1; 2 ], [ 3 ]) (Wiki_api.split_at 2 [ 1; 2; 3 ]) );
    ( "split_at more than the length" >:: fun _ ->
      assert_equal ([ 1; 2 ], []) (Wiki_api.split_at 5 [ 1; 2 ]) );
    ( "split_at 0" >:: fun _ ->
      assert_equal ([], [ 1; 2 ]) (Wiki_api.split_at 0 [ 1; 2 ]) );
    ( "batches with a shorter last batch" >:: fun _ ->
      assert_equal ~printer:int_lists
        [ [ 1; 2 ]; [ 3; 4 ]; [ 5 ] ]
        (Wiki_api.batches 2 [ 1; 2; 3; 4; 5 ]) );
    ( "batches of an empty list" >:: fun _ ->
      assert_equal ~printer:int_lists [] (Wiki_api.batches 3 []) );
    ( "batches of 50 titles: 120 titles make 3 batches" >:: fun _ ->
      let sizes =
        List.map List.length
          (Wiki_api.batches Wiki_api.batch_size (List.init 120 Fun.id))
      in
      assert_equal ~printer:ints [ 50; 50; 20 ] sizes );
    ( "title fixes: normalized, then redirects" >:: fun _ ->
      let info, _ = read response in
      assert_equal ~printer:string_pairs
        [ ("Ivory_Coast", "Ivory Coast"); ("Cote dIvoire", "Ivory Coast") ]
        info.fixes );
    ( "pages: redirects listed, or none" >:: fun _ ->
      let info, _ = read response in
      assert_equal
        [
          ("Ivory Coast", [ "Côte d'Ivoire"; "ISO 3166-1:CI" ]); ("Hey Jude", []);
        ]
        info.pages );
    ( "continue parameters are read" >:: fun _ ->
      let _, next = read response in
      assert_equal (Some [ ("rdcontinue", "123|456"); ("continue", "||") ]) next
    );
    ( "the last response has no continue" >:: fun _ ->
      let _, next = read last_response in
      assert_equal None next );
    ( "invalid JSON is an error" >:: fun _ ->
      assert_bool "expected Error"
        (Result.is_error (Wiki_api.read_response "not json")) );
    ( "JSON without a query is an error" >:: fun _ ->
      assert_bool "expected Error"
        (Result.is_error (Wiki_api.read_response {|{"batchcomplete": true}|}))
    );
    ( "real_title follows a normalization" >:: fun _ ->
      assert_equal ~printer:Fun.id "Ivory Coast"
        (Wiki_api.real_title (info_of_both ()) "Ivory_Coast") );
    ( "real_title follows a redirect" >:: fun _ ->
      assert_equal ~printer:Fun.id "Ivory Coast"
        (Wiki_api.real_title (info_of_both ()) "Cote dIvoire") );
    ( "real_title of an unknown title is itself" >:: fun _ ->
      assert_equal ~printer:Fun.id "Germany"
        (Wiki_api.real_title (info_of_both ()) "Germany") );
    ( "real_title follows two fixes in a row" >:: fun _ ->
      let info : Wiki_api.redirect_info =
        { fixes = [ ("a_b", "a b"); ("a b", "C") ]; pages = [] }
      in
      assert_equal ~printer:Fun.id "C" (Wiki_api.real_title info "a_b") );
    ( "redirects_of joins entries from both responses" >:: fun _ ->
      assert_equal ~printer:strings
        [ "Côte d'Ivoire"; "ISO 3166-1:CI"; "Republic of Ivory Coast" ]
        (Wiki_api.redirects_of (info_of_both ()) "Ivory Coast") );
    ( "redirects_of a page with none" >:: fun _ ->
      assert_equal ~printer:strings []
        (Wiki_api.redirects_of (info_of_both ()) "Hey Jude") );
  ]

let suite = "wiki_api" >::: tests
