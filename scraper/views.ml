(* views.ml

   Owner: Harini (primary), Roma (secondary)

   Page views of Wikipedia articles from the MediaWiki API, used to give each
   scraped answer a starting tier: answers whose articles are viewed less are
   assumed to be rarer answers. *)

open Yojson.Basic.Util

(** [views_url continue titles] is the MediaWiki API URL that asks for the daily
    page views of each article in [titles] over the last 60 days. With
    [redirects=1], a title that is itself a redirect is first followed to its
    real article, so its views are listed under the real title. [continue] is
    extra parameters copied from the previous response's ["continue"] object, or
    [[]] for the first request. Requires: [titles] has between 1 and
    [Wiki_api.batch_size] elements. *)
let views_url (continue : (string * string) list) (titles : string list) :
    string =
  let base = Uri.of_string "https://en.wikipedia.org/w/api.php" in
  let params =
    [
      ("titles", String.concat "|" titles);
      ("format", "json");
      ("pvipdays", "60");
      ("action", "query");
      ("prop", "pageviews");
      ("redirects", "1");
      ("formatversion", "2");
    ]
    @ continue
  in
  Uri.to_string (Uri.with_query' base params)

(** [total_views page] is the sum of the daily views in the ["pageviews"] object
    of the page object [page], e.g. 1514 for
    [{"title": "Hydrogen", "pageviews": {"2026-12-01": 1514, "2026-12-02":
     null}}]. A day with no count ([null]) adds 0, and a page with no
    ["pageviews"] has 0 views. *)
let total_views (page : Yojson.Basic.t) : int =
  match member "pageviews" page with
  | `Assoc days ->
      List.fold_left
        (fun acc (_, count) ->
          match count with
          | `Int n -> acc + n
          | _ -> acc)
        0 days
  | _ -> 0

(** [page_views json] is [(title, views)] for each page in the MediaWiki
    response [json], in order, where [views] is [total_views] of that page.
    Raises: [Type_error] if [json] is not a query response (no ["query"] object
    with a ["pages"] list, or a page without a string ["title"]). *)
let page_views (json : Yojson.Basic.t) : (string * int) list =
  let pages = to_list (member "pages" (member "query" json)) in
  List.map
    (fun page ->
      let title = to_string (member "title" page) in
      let views = total_views page in
      (title, views))
    pages

(** [read_views body] is [Ok (views, next)] where [views] is [page_views] of the
    MediaWiki response [body] and [next] is [Wiki_api.continue_params] of it. It
    is [Error msg] if [body] is not valid JSON or not a query response. *)
let read_views (body : string) :
    ((string * int) list * (string * string) list option, string) result =
  try
    let json = Yojson.Basic.from_string body in
    Ok (page_views json, Wiki_api.continue_params json)
  with
  | Yojson.Json_error msg -> Error ("unexpected page views API response: " ^ msg)
  | Type_error (msg, _) -> Error ("unexpected page views API response: " ^ msg)

(** [fetch_views titles] is a promise of [Ok views], the [(title, views)] pairs
    the page views API gives for [titles], following ["continue"] until the last
    response. It is [Error msg] if any request fails or any response cannot be
    read. Requires: [titles] has between 1 and [Wiki_api.batch_size] elements.
*)
let fetch_views (titles : string list) :
    ((string * int) list, string) result Lwt.t =
  (* [continue]: extra parameters for the next request ([] at first). [so_far]:
     every (title, views) pair collected so far. *)
  let rec loop continue so_far =
    (* download the page (or read it from the cache) and wait for it *)
    match%lwt Fetch.fetch (views_url continue titles) with
    | Error msg -> Lwt.return (Error msg) (* download failed: stop *)
    | Ok body -> (
        match read_views body with
        | Error msg -> Lwt.return (Error msg) (* not a valid response: stop *)
        | Ok (views, next) -> (
            (* add this response's pairs *)
            let so_far = so_far @ views in
            match next with
            | None -> Lwt.return (Ok so_far) (* last response: done *)
            | Some next_continue ->
                (* more to get: ask again *)
                loop next_continue so_far))
  in
  loop [] []

(** [fetch_all_views titles] is a promise of [Ok views], the [(title, views)]
    pairs for all of [titles], in any number. [titles] is split into groups of
    [Wiki_api.batch_size], and the groups are fetched one after another with
    [fetch_views]. It is [Error msg] as soon as any group fails; the remaining
    groups are not fetched. [fetch_all_views []] is [Ok []]. *)
let fetch_all_views (titles : string list) :
    ((string * int) list, string) result Lwt.t =
  (* [groups]: the batches still to fetch. [so_far]: pairs collected so far. *)
  let rec loop groups so_far =
    match groups with
    | [] -> Lwt.return (Ok so_far) (* no batches left: done *)
    | group :: rest -> (
        (* fetch one batch, wait for it, then do the rest *)
        match%lwt
          fetch_views group
        with
        | Error msg -> Lwt.return (Error msg) (* a batch failed: stop *)
        | Ok views -> loop rest (so_far @ views))
  in
  (* split the titles into batches of 50 and start with nothing collected *)
  loop (Wiki_api.batches Wiki_api.batch_size titles) []

(** [views_of views title] is the total views listed for [title] in [views],
    adding up every entry for it, since a page can be listed in more than one
    response (once without views, once with them). It is 0 if [title] is not
    listed. *)
let views_of (views : (string * int) list) (title : string) : int =
  List.fold_left
    (fun total (page, n) -> if page = title then total + n else total)
    0 views

(** [tiers_from_views views] is one starting tier per answer in [views] (pairs
    of an answer and its page views), in the same order, from Rarity's cutoffs:
    more views means a more common tier. Every answer is [Sand] if there are no
    views or Rarity rejects the input. *)
let tiers_from_views (views : (string * int) list) : Camillion.Tier.t list =
  (* total views in this prompt *)
  let total = List.fold_left (fun sum (_, v) -> sum + v) 0 views in
  (* fallback: every answer is Sand *)
  let all_sand = List.map (fun _ -> Camillion.Tier.Sand) views in
  if total = 0 then all_sand
  else
    (* one Rarity record per answer *)
    let counts =
      List.map
        (fun (name, v) ->
          {
            Camillion.Rarity.answer = name;
            player_count = 0;
            prior_share = float_of_int v /. float_of_int total;
          })
        views
    in
    (* blend, then assign tiers; keep only the tiers *)
    match Camillion.Rarity.blend counts with
    | Error _ -> all_sand
    | Ok blended -> (
        match Camillion.Rarity.assign_tiers blended with
        | Error _ -> all_sand
        | Ok tiered ->
            List.map
              (fun (r : Camillion.Rarity.answer_with_tier) -> r.tier)
              tiered)
