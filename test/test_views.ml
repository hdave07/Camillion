(* test_views.ml

   Owner: Harini

   OUnit tests for the scraper's Views module, on small hand-written MediaWiki
   page views responses shaped like the real ones (formatversion=2). Expected
   totals were added up by hand from each response.

   [fetch_views] needs the network, so it is checked by running [make scrape];
   only the no-titles case of [fetch_all_views] (which makes no request) is
   tested here. *)

open OUnit2
open Scraper

(** [pairs ps] is a readable form of the [(title, views)] pairs [ps]. *)
let pairs (ps : (string * int) list) : string =
  "["
  ^ String.concat "; "
      (List.map (fun (t, n) -> t ^ ": " ^ string_of_int n) ps)
  ^ "]"

(** [json s] is the JSON value written in [s]. *)
let json (s : string) : Yojson.Basic.t = Yojson.Basic.from_string s

(** [query_param url key] is the value of [key] in the query of [url], or [""]
    if [url] has no such parameter. *)
let query_param (url : string) (key : string) : string =
  match Uri.get_query_param (Uri.of_string url) key with
  | Some value -> value
  | None -> ""

(** [response] is one page views response for "Hydrogen", "Ununennium" and
    "Ivory Coast": Hydrogen has a [null] day, Ununennium has views on every
    day, Ivory Coast has no ["pageviews"] yet, and more results remain. *)
let response =
  {|{
  "continue": { "pvicontinue": "2", "continue": "||" },
  "query": { "pages": [
    { "pageid": 1, "ns": 0, "title": "Hydrogen",
      "pageviews": { "2026-12-01": 1514, "2026-12-02": 1715, "2026-12-03": null } },
    { "pageid": 2, "ns": 0, "title": "Ununennium",
      "pageviews": { "2026-12-01": 471, "2026-12-02": 517 } },
    { "pageid": 3, "ns": 0, "title": "Ivory Coast" }
  ] }
}|}

(** [last_response] is the final response (no ["continue"]), now listing
    Ivory Coast's views. *)
let last_response =
  {|{ "query": { "pages": [
    { "pageid": 3, "ns": 0, "title": "Ivory Coast",
      "pageviews": { "2026-12-01": 3000, "2026-12-02": null } }
  ] } }|}

(** [read body] is the views and continue parameters in [body]. Fails the
    test if [body] cannot be read. *)
let read (body : string) : (string * int) list * (string * string) list option
    =
  match Views.read_views body with
  | Ok result -> result
  | Error msg -> assert_failure msg

(** [both] is every pair from [response] then [last_response], as
    [fetch_views] joins them. *)
let both () : (string * int) list =
  let first, _ = read response in
  let second, _ = read last_response in
  first @ second

let url_tests =
  [
    ( "url asks for page views of the titles" >:: fun _ ->
      let url = Views.views_url [] [ "Hydrogen"; "Ivory Coast" ] in
      assert_equal ~printer:Fun.id "query" (query_param url "action");
      assert_equal ~printer:Fun.id "pageviews" (query_param url "prop");
      assert_equal ~printer:Fun.id "Hydrogen|Ivory Coast"
        (query_param url "titles");
      assert_equal ~printer:Fun.id "60" (query_param url "pvipdays");
      assert_equal ~printer:Fun.id "1" (query_param url "redirects");
      assert_equal ~printer:Fun.id "2" (query_param url "formatversion") );
    ( "url goes to English Wikipedia's API" >:: fun _ ->
      let url = Uri.of_string (Views.views_url [] [ "Hydrogen" ]) in
      assert_equal ~printer:Fun.id "en.wikipedia.org"
        (Option.value (Uri.host url) ~default:"");
      assert_equal ~printer:Fun.id "/w/api.php" (Uri.path url) );
    ( "url includes the continue parameters" >:: fun _ ->
      let url = Views.views_url [ ("pvicontinue", "2") ] [ "Hydrogen" ] in
      assert_equal ~printer:Fun.id "2" (query_param url "pvicontinue") );
    ( "first url has no continue parameter" >:: fun _ ->
      let url = Views.views_url [] [ "Hydrogen" ] in
      assert_equal ~printer:Fun.id "" (query_param url "pvicontinue") );
  ]

let total_tests =
  [
    ( "total adds up every day" >:: fun _ ->
      (* 471 + 517 *)
      assert_equal ~printer:string_of_int 988
        (Views.total_views
           (json {|{"title": "Ununennium",
                    "pageviews": {"2026-12-01": 471, "2026-12-02": 517}}|}))
    );
    ( "a null day adds 0" >:: fun _ ->
      (* 1514 + 1715 + 0 *)
      assert_equal ~printer:string_of_int 3229
        (Views.total_views
           (json {|{"title": "Hydrogen",
                    "pageviews": {"2026-12-01": 1514, "2026-12-02": 1715,
                                  "2026-12-03": null}}|}))
    );
    ( "only null days is 0" >:: fun _ ->
      assert_equal ~printer:string_of_int 0
        (Views.total_views
           (json {|{"title": "X", "pageviews": {"2026-12-01": null}}|})) );
    ( "no days is 0" >:: fun _ ->
      assert_equal ~printer:string_of_int 0
        (Views.total_views (json {|{"title": "X", "pageviews": {}}|})) );
    ( "no pageviews field is 0" >:: fun _ ->
      assert_equal ~printer:string_of_int 0
        (Views.total_views (json {|{"title": "Ivory Coast"}|})) );
    ( "pageviews that is not an object is 0" >:: fun _ ->
      assert_equal ~printer:string_of_int 0
        (Views.total_views (json {|{"title": "X", "pageviews": 5}|})) );
  ]

let page_tests =
  [
    ( "page_views lists every page in order" >:: fun _ ->
      assert_equal ~printer:pairs
        [ ("Hydrogen", 3229); ("Ununennium", 988); ("Ivory Coast", 0) ]
        (Views.page_views (json response)) );
    ( "page_views of no pages is empty" >:: fun _ ->
      assert_equal ~printer:pairs []
        (Views.page_views (json {|{"query": {"pages": []}}|})) );
  ]

let read_tests =
  [
    ( "read_views gives the views and the continue parameters" >:: fun _ ->
      let views, next = read response in
      assert_equal ~printer:pairs
        [ ("Hydrogen", 3229); ("Ununennium", 988); ("Ivory Coast", 0) ]
        views;
      assert_equal (Some [ ("pvicontinue", "2"); ("continue", "||") ]) next );
    ( "the last response has no continue" >:: fun _ ->
      let views, next = read last_response in
      assert_equal ~printer:pairs [ ("Ivory Coast", 3000) ] views;
      assert_equal None next );
    ( "text that is not JSON is an error" >:: fun _ ->
      (* what Wikipedia sends when it rate limits *)
      assert_bool "expected Error"
        (Result.is_error
           (Views.read_views "You are making too many requests to the API.")) );
    ( "JSON without a query is an error" >:: fun _ ->
      assert_bool "expected Error"
        (Result.is_error (Views.read_views {|{"batchcomplete": true}|})) );
    ( "a page without a title is an error" >:: fun _ ->
      assert_bool "expected Error"
        (Result.is_error
           (Views.read_views {|{"query": {"pages": [{"pageid": 1}]}}|})) );
  ]

let views_of_tests =
  [
    ( "views_of a title listed once" >:: fun _ ->
      assert_equal ~printer:string_of_int 988 (Views.views_of (both ()) "Ununennium")
    );
    ( "views_of adds up a title listed twice" >:: fun _ ->
      (* 0 from the first response + 3000 from the last *)
      assert_equal ~printer:string_of_int 3000
        (Views.views_of (both ()) "Ivory Coast") );
    ( "views_of a title not listed is 0" >:: fun _ ->
      assert_equal ~printer:string_of_int 0 (Views.views_of (both ()) "Germany")
    );
    ( "views_of an empty list is 0" >:: fun _ ->
      assert_equal ~printer:string_of_int 0 (Views.views_of [] "Hydrogen") );
  ]

(** [cache url body] saves [body] as the cached download of [url], so that
    [Fetch.fetch url] reads it instead of using the network. The cache folder
    is made inside the test's own folder if it does not exist. *)
let cache (url : string) (body : string) : unit =
  if not (Sys.file_exists "data") then Sys.mkdir "data" 0o755;
  if not (Sys.file_exists Fetch.cache_dir) then Sys.mkdir Fetch.cache_dir 0o755;
  let channel = open_out_bin (Fetch.cache_path url) in
  output_string channel body;
  close_out channel

(** [titles] is the titles the cached test responses are for. *)
let titles = [ "Hydrogen"; "Ununennium"; "Ivory Coast" ]

(** [cache_both ()] caches [response] as the first request for [titles] and
    [last_response] as the request that continues from it. *)
let cache_both () : unit =
  cache (Views.views_url [] titles) response;
  cache
    (Views.views_url [ ("pvicontinue", "2"); ("continue", "||") ] titles)
    last_response

let fetch_tests =
  [
    ( "fetch_views follows continue and joins both responses" >:: fun _ ->
      cache_both ();
      match Lwt_main.run (Views.fetch_views titles) with
      | Ok views -> assert_equal ~printer:pairs (both ()) views
      | Error msg -> assert_failure msg );
    ( "fetch_all_views of one batch is the same as fetch_views" >:: fun _ ->
      cache_both ();
      match Lwt_main.run (Views.fetch_all_views titles) with
      | Ok views -> assert_equal ~printer:pairs (both ()) views
      | Error msg -> assert_failure msg );
    ( "fetch_views stops with an error on a bad response" >:: fun _ ->
      let bad = [ "Bad page" ] in
      cache (Views.views_url [] bad) "You are making too many requests.";
      assert_bool "expected Error"
        (Result.is_error (Lwt_main.run (Views.fetch_views bad))) );
    ( "fetch_all_views stops with an error on a bad batch" >:: fun _ ->
      let bad = [ "Bad page" ] in
      cache (Views.views_url [] bad) "You are making too many requests.";
      assert_bool "expected Error"
        (Result.is_error (Lwt_main.run (Views.fetch_all_views bad))) );
    ( "fetch_all_views of no titles makes no request" >:: fun _ ->
      match Lwt_main.run (Views.fetch_all_views []) with
      | Ok views -> assert_equal ~printer:pairs [] views
      | Error msg -> assert_failure msg );
  ]

let suite =
  "views"
  >::: url_tests @ total_tests @ page_tests @ read_tests @ views_of_tests
       @ fetch_tests
