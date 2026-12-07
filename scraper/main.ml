(* main.ml

   Owner: Harini (primary), Roma (secondary)

   Offline scraper, run with [make scrape] from the repo root. For each source
   in [Config.sources], fetches the Wikipedia list page (cached in data/raw/),
   extracts its answers with [Parse], and writes all prompts to
   data/bank/scraped.json in the Bank format.

   MS3: each answer's aliases come from its Wikipedia redirects (Wiki_api),
   filtered by Alias, and its starting tier from its article's page views
   (Views), using Rarity's cutoffs. *)

open Scraper

(** [output_path] is the bank file the scraper writes. *)
let output_path = "data/bank/scraped.json"

(** [page_url page] is the URL of the English Wikipedia article [page]. *)
let page_url (page : string) : string = "https://en.wikipedia.org/wiki/" ^ page

(*Build the JSON values*)

(** [tier_name tier] is [tier] spelled as the bank file expects, e.g.
    ["JetStream"]. *)
let tier_name (tier : Camillion.Tier.t) : string =
  match tier with
  | Camillion.Tier.Sand -> "Sand"
  | Camillion.Tier.Breeze -> "Breeze"
  | Camillion.Tier.Updraft -> "Updraft"
  | Camillion.Tier.JetStream -> "JetStream"
  | Camillion.Tier.OneInACamillion -> "OneInACamillion"
  | Camillion.Tier.Interstellar -> "Interstellar"

(** [answer_json (name, aliases, tier)] is the bank JSON for the answer [name]
    with [aliases] and starting [tier]. *)
let answer_json
    ((name, aliases, tier) : string * string list * Camillion.Tier.t) :
    Yojson.Basic.t =
  `Assoc
    [
      ("canonical", `String name);
      ("aliases", `List (List.map (fun a -> `String a) aliases));
      ("tier", `String (tier_name tier));
    ]

(** [prompt_json source answers] is the bank JSON for the prompt described by
    [source], with [answers] (a name, its aliases and its tier) as its accepted
    answers. *)
let prompt_json (source : Config.source)
    (answers : (string * string list * Camillion.Tier.t) list) : Yojson.Basic.t
    =
  `Assoc
    [
      ("id", `String source.id);
      ("text", `String source.text);
      ("answers", `List (List.map answer_json answers));
    ]

(** [drop_same_names answers] is [answers] without each candidate whose name,
    after {!Camillion.Normalizer.normalize}, equals an earlier candidate's (e.g.
    "Nidoran♂" and "Nidoran♀" are both "nidoran"), since a player could not tell
    them apart. The first one is kept and the order is preserved. *)
let drop_same_names (answers : Parse.candidate list) : Parse.candidate list =
  let rec go seen rest =
    match rest with
    | [] -> []
    | (c : Parse.candidate) :: tail ->
        let key = Camillion.Normalizer.normalize c.name in
        if List.mem key seen then go seen tail else c :: go (key :: seen) tail
  in
  go [] answers

(** [alias_candidates info c] is the possible aliases for candidate [c]: the
    title of the article its link leads to, then that article's redirects. *)
let alias_candidates (info : Wiki_api.redirect_info) (c : Parse.candidate) :
    string list =
  let title = Wiki_api.real_title info c.wiki_title in
  title :: Wiki_api.redirects_of info title

(** [fetch_redirect_info source answers] is a promise of the redirects API's
    info for the articles of [answers]. If it cannot be fetched, it prints a
    warning and is [Wiki_api.empty_info], so the prompt is still written. *)
let fetch_redirect_info (source : Config.source)
    (answers : Parse.candidate list) : Wiki_api.redirect_info Lwt.t =
  let titles = List.map (fun (c : Parse.candidate) -> c.wiki_title) answers in
  match%lwt Wiki_api.fetch_all_redirects titles with
  | Ok info -> Lwt.return info
  | Error msg ->
      print_endline (source.id ^ ": no redirects, " ^ msg);
      Lwt.return Wiki_api.empty_info

(** [with_aliases info answers] is [answers] paired with their aliases, from the
    redirects in [info] filtered by [Alias]. *)
let with_aliases (info : Wiki_api.redirect_info)
    (answers : Parse.candidate list) : (string * string list) list =
  let pairs =
    List.map
      (fun (c : Parse.candidate) ->
        (c.name, Alias.aliases_for c.name (alias_candidates info c)))
      answers
  in
  Alias.remove_conflicts pairs

(** [starting_tiers source info answers] is a promise of one starting tier per
    answer in [answers], in order, from the page views of each answer's real
    article (found with [info]). If the views cannot be fetched, it prints a
    warning and every answer is [Sand]. *)
let starting_tiers (source : Config.source) (info : Wiki_api.redirect_info)
    (answers : Parse.candidate list) : Camillion.Tier.t list Lwt.t =
  (* views are listed under the real article title, after redirects *)
  let titles =
    List.map
      (fun (c : Parse.candidate) -> Wiki_api.real_title info c.wiki_title)
      answers
  in
  match%lwt Views.fetch_all_views titles with
  | Error msg ->
      print_endline (source.id ^ ": no page views, all Sand, " ^ msg);
      Lwt.return (List.map (fun _ -> Camillion.Tier.Sand) answers)
  | Ok views ->
      (* pair each answer's name with its total views *)
      let name_views =
        List.map2
          (fun (c : Parse.candidate) title ->
            (c.name, Views.views_of views title))
          answers titles
      in
      Lwt.return (Views.tiers_from_views name_views)

(** [alias_count answers] is the total number of aliases in [answers]. *)
let alias_count (answers : (string * string list) list) : int =
  List.fold_left
    (fun total (_, aliases) -> total + List.length aliases)
    0 answers

(** [scrape_source source] is a promise of [Some json], the bank JSON for
    [source], built from its fetched and parsed list page, with aliases. If the
    page cannot be fetched or parsed, it prints why and is [None], so that one
    broken source does not stop the others. *)
let scrape_source (source : Config.source) : Yojson.Basic.t option Lwt.t =
  (*wait for page*)
  match%lwt Fetch.fetch (page_url source.page) with
  | Error msg ->
      print_endline (source.id ^ ": skipped, " ^ msg);
      Lwt.return None
  | Ok html -> (
      match Parse.extract source.extractor html with
      | Error msg ->
          print_endline (source.id ^ ": skipped, " ^ msg);
          Lwt.return None
      | Ok answers ->
          let answers = drop_same_names answers in
          (* fetch the redirects once: used for aliases and for real titles *)
          let%lwt info = fetch_redirect_info source answers in
          let aliased = with_aliases info answers in
          let%lwt tiers = starting_tiers source info answers in
          (* put each (name, aliases) together with its tier *)
          let full =
            List.map2
              (fun (name, aliases) tier -> (name, aliases, tier))
              aliased tiers
          in
          Printf.printf "%s: %d answers, %d aliases\n" source.id
            (List.length full) (alias_count aliased);
          Lwt.return (Some (prompt_json source full)))

(** [main ()] is a promise that scrapes every source in [Config.sources], one at
    a time, and writes the prompts that succeeded to [output_path]. *)
let main () : unit Lwt.t =
  (*scrapes source on each source one after another --> to be changed*)
  let%lwt results = Lwt_list.map_s scrape_source Config.sources in
  (*Keeps the Some s and Fun.id is the function that returns its output*)
  let prompts = List.filter_map Fun.id results in
  (*turns ocaml list of JSON to one JSON*)
  let json = `List prompts in
  (*turns jSON to readable test, stored in fetch*)
  let%lwt () =
    Fetch.write_file output_path (Yojson.Basic.pretty_to_string json)
  in
  Printf.printf "wrote %d prompts to %s\n" (List.length prompts) output_path;
  Lwt.return ()

let () = Lwt_main.run (main ())
