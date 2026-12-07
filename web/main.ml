(* main.ml

   Owner: Meira (primary), Saranya (secondary)

   Browser front end, compiled to JavaScript with Js_of_ocaml. It plays one
   round: a start screen, then for each prompt a 25-second countdown, an answer
   box and the camel rising through a pixel-art scene (balloons, then a hot-air
   balloon, then a rocket), then a results screen with stats, a share row and a
   "New challenge" button. The sprites and fonts live in web/static.

   The browser holds no answers. It asks the server for the round (GET
   /api/round), sends each answer (POST /api/answer) and learns only the tier.
   Round state, scoring and the timeout rule come from the shared [Engine] and
   [Scoring] modules; the display helpers come from [Present]. Only DOM, timer
   and network code lives here. *)

open Js_of_ocaml
open Js_of_ocaml_lwt
open Camillion

let ( let* ) = Lwt.bind

(* ---------- DOM helpers ---------- *)

let by_id id = Dom_html.getElementById id
let set_html id html = (by_id id)##.innerHTML := Js.string html
let set_text id text = (by_id id)##.textContent := Js.some (Js.string text)

let set_style id css =
  (by_id id)##setAttribute (Js.string "style") (Js.string css)

let set_attr id name value =
  (by_id id)##setAttribute (Js.string name) (Js.string value)

let set_class id name = (by_id id)##.className := Js.string name

(* Text that came from the server goes through [escape] before it is placed in
   an HTML template. *)
let escape s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (function
      | '&' -> Buffer.add_string buf "&amp;"
      | '<' -> Buffer.add_string buf "&lt;"
      | '>' -> Buffer.add_string buf "&gt;"
      | '"' -> Buffer.add_string buf "&quot;"
      | '\'' -> Buffer.add_string buf "&#39;"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let answer_input () =
  match Dom_html.getElementById_coerce "answer" Dom_html.CoerceTo.input with
  | Some input -> input
  | None -> failwith "missing #answer"

let answer_form () =
  match Dom_html.getElementById_coerce "answer-form" Dom_html.CoerceTo.form with
  | Some form -> form
  | None -> failwith "missing #answer-form"

let seed_form () =
  match Dom_html.getElementById_coerce "seed-form" Dom_html.CoerceTo.form with
  | Some form -> form
  | None -> failwith "missing #seed-form"

let seed_input () =
  match Dom_html.getElementById_coerce "seed-input" Dom_html.CoerceTo.input with
  | Some input -> input
  | None -> failwith "missing #seed-input"

let set_form_enabled enabled =
  (answer_input ())##.disabled := Js.bool (not enabled);
  match Dom_html.getElementById_coerce "submit" Dom_html.CoerceTo.button with
  | Some button -> button##.disabled := Js.bool (not enabled)
  | None -> ()

(* Seconds since the epoch, from the browser's clock. *)
let now () = Js.to_float (new%js Js.date_now)##getTime /. 1000.

(* Today's seed, the date as one number (20261204 for 4 Dec 2026). The browser
   always sends its seed explicitly, so the seed shown at the end of a round is
   exactly the one the server used, and any past day's round has its own
   seed. *)
let daily_seed () =
  let d = new%js Js.date_now in
  (d##getFullYear * 10000) + ((d##getMonth + 1) * 100) + d##getDate

(* Whether [y]-[m]-[d] is a real calendar date. *)
let valid_date y m d =
  let leap = (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0 in
  let days =
    match m with
    | 2 -> if leap then 29 else 28
    | 4 | 6 | 9 | 11 -> 30
    | _ -> 31
  in
  y >= 2000 && m >= 1 && m <= 12 && d >= 1 && d <= days

(* A seed typed by the player. Two kinds are accepted: - a day, as 2026-12-03 or
   20261203: it must be a real date that is today or earlier, since a day that
   has not happened yet has no round to play; - a challenge seed from a shared
   result, which is always nine digits (see [fresh_seed]), so it can never be
   mistaken for a date. Anything else is an [Error] with the message to show. *)
let seed_of_text text =
  let digits = Buffer.create 9 in
  let valid = ref true in
  String.iter
    (fun c ->
      match c with
      | '0' .. '9' -> Buffer.add_char digits c
      | '-' | '/' | ' ' -> ()
      | _ -> valid := false)
    text;
  let digits = Buffer.contents digits in
  let bad = Error "Type a date as YYYY-MM-DD, like 2026-12-03." in
  if (not !valid) || digits = "" then bad
  else
    match String.length digits with
    | 8 ->
        let n = int_of_string digits in
        let y = n / 10000 and m = n / 100 mod 100 and d = n mod 100 in
        if not (valid_date y m d) then bad
        else if n > daily_seed () then
          Error
            "That day hasn't happened yet. Type today's date or an earlier one."
        else Ok n
    | 9 -> Ok (int_of_string digits)
    | _ -> bad

(* Heading for a round: today's is the daily one, any other seed shows
   itself. *)
let seed_label seed =
  if seed = daily_seed () then "Daily" else Printf.sprintf "Seed %d" seed

(* ---------- Talking to the server ---------- *)

let unreachable = "Could not reach the server. Is it running?"

(* The server reports problems as {"error": "..."}. *)
let error_message ~code content =
  let fallback = Printf.sprintf "The server answered with status %d." code in
  match Yojson.Safe.from_string content with
  | `Assoc fields -> (
      match List.assoc_opt "error" fields with
      | Some (`String message) -> message
      | _ -> fallback)
  | _ -> fallback
  | exception Yojson.Json_error _ -> fallback

(* [request ?body url] is the response body of a GET (no [body]) or a POST of
   the JSON text [body], or an error message for the player. *)
let request ?body url =
  Lwt.catch
    (fun () ->
      let* frame =
        match body with
        | None -> XmlHttpRequest.perform_raw_url url
        | Some json ->
            XmlHttpRequest.perform_raw_url
              ~headers:[ ("Content-Type", "application/json") ]
              ~contents:(`String json) ~override_method:`POST url
      in
      let code = frame.XmlHttpRequest.code in
      let content = frame.XmlHttpRequest.content in
      if code = 200 then Lwt.return (Ok content)
      else if code = 0 then Lwt.return (Error unreachable)
      else Lwt.return (Error (error_message ~code content)))
    (fun _ -> Lwt.return (Error unreachable))

let parse_json content =
  match Yojson.Safe.from_string content with
  | json -> Ok json
  | exception Yojson.Json_error msg ->
      Error ("The server sent something unexpected: " ^ msg)

(* The round for [seed]: the same seed always gives the same prompts. Today's
   daily round is the one whose seed is [daily_seed ()]. *)
let load_round ~seed () =
  let url = Printf.sprintf "/api/round?seed=%d" seed in
  let* response = request url in
  Lwt.return
    (Result.bind response (fun content ->
         Result.bind (parse_json content) (fun json ->
             Result.map
               (fun (round : Api.round_response) -> round.prompts)
               (Api.round_response_of_json json))))

let post_answer ~prompt_id ~text ~elapsed_seconds =
  let body =
    Yojson.Safe.to_string
      (Api.answer_request_to_json { Api.prompt_id; text; elapsed_seconds })
  in
  let* response = request ~body "/api/answer" in
  Lwt.return
    (Result.bind response (fun content ->
         Result.bind (parse_json content) Api.answer_response_of_json))

(* ---------- The scene: sky, camel and balloons ---------- *)

(* The camel changes vehicle as it climbs: a bunch of balloons, then a hot-air
   balloon, then a rocket. The cut-offs match the zones in [Present.zone_name]
   (open sky to jet stream at 32 miles, space at 100). The scene shows one
   lift-off at a time, so the miles here are those of the latest prompt. *)
type stage =
  | Balloons
  | Hot_air
  | Rocket

let stage_of_miles miles =
  if miles < 32 then Balloons else if miles < 100 then Hot_air else Rocket

let stage_class = function
  | Balloons -> "stage-balloons"
  | Hot_air -> "stage-hotair"
  | Rocket -> "stage-rocket"

let stage_sprite = function
  | Balloons -> ("/static/img/camel.svg", "A pixel camel under its balloons")
  | Hot_air ->
      ( "/static/img/camel-hot-air.svg",
        "A pixel camel riding a hot-air balloon basket" )
  | Rocket -> ("/static/img/camel-rocket.svg", "A pixel camel riding a rocket")

(* Balloons are tied in bunches of [bunch_size], up to [max_bunches] bunches
   side by side; any more show as a "+N" tag. *)
let bunch_size = 7
let max_bunches = 3
let max_balloons_shown = bunch_size * max_bunches
let balloon_colours = [| "red"; "gold"; "blue"; "green"; "purple"; "pink" |]

(* Where each balloon of a bunch sits, in sprite pixels from the bunch's top
   left, in the order they are added: the middle one first, then outwards, so a
   bunch of any size looks round. The strings meet at the knot below. *)
let bunch_slots =
  [|
    (9., 10.);
    (4., 8.);
    (14., 8.);
    (0., 12.5);
    (18., 12.5);
    (6.5, 1.5);
    (11.5, 0.);
  |]

let bunch_width = 24.
let bunch_step = 22.
let knot = (12., 22.)
let balloon_w = 6.
let balloon_h = 9.6
let bunch_height = 26.

(* What the scene is showing right now, so an update only animates what is new:
   balloons beyond [!shown_balloons] pop in, and a stage change swaps the
   sprite. *)
let shown_balloons = ref 0
let shown_stage = ref Balloons

let balloons_html ~fresh_from total =
  let shown = max 0 (min max_balloons_shown total) in
  if shown = 0 then ""
  else
    let bunches = (shown + bunch_size - 1) / bunch_size in
    let width = bunch_width +. (bunch_step *. float_of_int (bunches - 1)) in
    let strings = Buffer.create 256 in
    let balloons = Buffer.create 512 in
    (* The balloons are split evenly over the bunches, so eight are two bunches
       of four and not seven and a lonely one. *)
    let base = shown / bunches and extra = shown mod bunches in
    let bunch_of i =
      let big = extra * (base + 1) in
      if i < big then (i / (base + 1), i mod (base + 1))
      else (extra + ((i - big) / base), (i - big) mod base)
    in
    for i = 0 to shown - 1 do
      let b, slot = bunch_of i in
      let x, y = bunch_slots.(slot) in
      let x = x +. (bunch_step *. float_of_int b) in
      let kx = fst knot +. (bunch_step *. float_of_int b) in
      (* the string from this balloon to its bunch's knot, and the knot's string
         down to the camel *)
      Buffer.add_string strings
        (Printf.sprintf {|<line x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f"/>|}
           (x +. (balloon_w /. 2.))
           (y +. balloon_h -. 0.4)
           kx (snd knot));
      if slot = 0 then
        Buffer.add_string strings
          (Printf.sprintf {|<line x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f"/>|} kx
             (snd knot) (width /. 2.) bunch_height);
      let colour = balloon_colours.(i mod Array.length balloon_colours) in
      let pop, delay =
        if i >= fresh_from then (" pop", (i - fresh_from) * 140) else ("", 0)
      in
      (* balloons nearer the knot are in front *)
      let z = 10 - (slot * 1) in
      Buffer.add_string balloons
        (Printf.sprintf
           {|<img class="balloon%s" src="/static/img/balloon-%s.svg" alt="" style="left:calc(var(--u)*%.1f);top:calc(var(--u)*%.1f);z-index:%d;animation-delay:%dms" />|}
           pop colour x y z delay)
    done;
    let more =
      if total > max_balloons_shown then
        Printf.sprintf {|<span class="more">+%d</span>|}
          (total - max_balloons_shown)
      else ""
    in
    Printf.sprintf
      {|<div class="cluster" style="width:calc(var(--u)*%.1f)"><svg class="strings" viewBox="0 0 %.1f %.1f" preserveAspectRatio="none" aria-hidden="true">%s</svg>%s%s</div>|}
      width width bunch_height (Buffer.contents strings)
      (Buffer.contents balloons) more

let scene_html =
  {|<section id="scene" class="stage-balloons" aria-label="The camel and its balloons">
  <div id="stars" aria-hidden="true">
    <img class="sprite moon" src="/static/img/moon.svg" alt="" />
    <img class="sprite planet" src="/static/img/planet.svg" alt="" />
  </div>
  <div id="clouds" aria-hidden="true">
    <img class="cloud cloud-a" src="/static/img/cloud.svg" alt="" />
    <img class="cloud cloud-b" src="/static/img/cloud.svg" alt="" />
  </div>
  <div id="camel-group">
    <div id="vehicle">
      <div id="bob">
        <div id="balloons" aria-hidden="true"></div>
        <img id="camel" src="/static/img/camel.svg" alt="A pixel camel under its balloons" />
      </div>
      <img id="flame" src="/static/img/flame.svg" alt="" />
    </div>
  </div>
  <div id="dunes" aria-hidden="true"></div>
  <div id="toast" aria-live="polite"></div>
  <div id="readout">0 miles</div>
</section>|}

(* The most a single lift-off can climb: an Interstellar answer. The camel's
   height is the share of this, so each prompt starts from the ground. *)
let lift_max_miles = Scoring.miles_for_tier Tier.Interstellar

(* The backdrop and the camel's height for a lift-off worth [miles]. *)
let update_backdrop ?shown ~miles () =
  let fraction = Present.altitude_fraction ~max_miles:lift_max_miles miles in
  let level = Present.scene_level miles in
  set_style "scene" ("background:" ^ Present.sky_colour level);
  (* The rise itself is in CSS (--rise times --max-rise), so the scene scales
     down on a phone without any change here. *)
  set_style "camel-group" (Printf.sprintf "--rise:%.3f" fraction);
  set_style "stars"
    (Printf.sprintf "opacity:%.2f" (Float.max 0. ((level -. 0.6) /. 0.4)));
  set_style "clouds"
    (Printf.sprintf "opacity:%.2f"
       (Float.min 1. (Float.max 0. ((0.9 -. level) /. 0.2))));
  let ground = Present.ground_visibility miles in
  set_style "dunes"
    (Printf.sprintf "opacity:%.2f;transform:translateY(%dpx)" ground
       (int_of_float ((1. -. ground) *. 120.)));
  set_text "readout"
    (Printf.sprintf "%d miles \u{00B7} %s"
       (Option.value shown ~default:miles)
       (Present.zone_name miles))

(* What the camel rides: the vehicle for [miles] and [balloons] balloons. *)
let update_vehicle ~miles ~balloons =
  let stage = stage_of_miles miles in
  if stage <> !shown_stage then (
    let src, alt = stage_sprite stage in
    set_attr "camel" "src" src;
    set_attr "camel" "alt" alt;
    set_class "scene" (stage_class stage);
    shown_stage := stage);
  set_html "balloons" (balloons_html ~fresh_from:!shown_balloons balloons);
  shown_balloons := max 0 (min max_balloons_shown balloons)

(* A lift-off worth [miles] miles and [balloons] balloons. The readout counts
   [shown] miles (the round's running total) when given, while its zone is the
   one the camel is in. *)
let update_scene ?shown ~miles ~balloons () =
  update_backdrop ?shown ~miles ();
  update_vehicle ~miles ~balloons

(* Between prompts the camel comes back down to the sand: the sky and the
   camel's height go back to the ground at once, and once it has landed the
   balloons are swapped for the ground-level balloons again. The landing runs in
   the background so the next prompt shows straight away instead of waiting for
   the camel; [landing] is that pending swap, and the next lift-off waits for it
   so the two never overlap. *)
let landing : unit Lwt.t ref = ref Lwt.return_unit

let descend ?shown () =
  update_backdrop ?shown ~miles:0 ();
  landing :=
    let* () = Lwt_js.sleep 1.7 in
    update_vehicle ~miles:0 ~balloons:0;
    Lwt.return_unit

(* Called when a new round's screen is built: the scene starts on the ground
   with the first stage and no balloons. *)
let reset_scene () =
  Lwt.cancel !landing;
  landing := Lwt.return_unit;
  shown_balloons := 0;
  shown_stage := Balloons

(* ---------- Screens ---------- *)

let all_tiers =
  Tier.[ Sand; Breeze; Updraft; JetStream; OneInACamillion; Interstellar ]

(* The six tiers and their miles, read from the shared modules so the legend
   cannot drift from the scoring. *)
let legend_html =
  String.concat ""
    (List.map
       (fun tier ->
         Printf.sprintf {|<li class="chip tier-%s">%s <b>%d mi</b></li>|}
           (Api.tier_to_string tier) (Present.tier_label tier)
           (Scoring.miles_for_tier tier))
       all_tiers)

let start_screen_html () =
  {|<main class="card">
  <div class="hero" aria-hidden="true">
    <img class="cloud cloud-a" src="/static/img/cloud.svg" alt="" />
    <img class="cloud cloud-b" src="/static/img/cloud.svg" alt="" />
    <div class="dunes" id="hero-dunes"></div>
    <img class="sprite hero-camel" src="/static/img/camel.svg" alt="" />
  </div>
  <h1>Camillion</h1>
  <p class="lede">The rarest valid answer wins. Answer each prompt before the
  clock runs out: the rarer your answer, the more balloons lift your camel.</p>
  <ul class="legend" aria-label="Tiers and the miles each is worth">|}
  ^ legend_html
  ^ {|</ul>
  <button id="start" class="primary">Start today&rsquo;s round</button>
  <form id="seed-form" class="seed-row" autocomplete="off">
    <label for="seed-input">Play a past day or a seed</label>
    <div class="seed-controls">
      <input id="seed-input" type="text" inputmode="numeric"
        placeholder="YYYY-MM-DD, e.g. 2026-12-03" />
      <button id="seed-go" class="secondary" type="submit">Play seed</button>
    </div>
  </form>
  <p class="hint">Type a date as YYYY-MM-DD (or 20261203) to play that day&rsquo;s
  round. Today&rsquo;s is |}
  ^ string_of_int (daily_seed ())
  ^ {|, and future days aren&rsquo;t available. You can also paste the
  nine-digit seed from a shared challenge.</p>
  <p id="start-status" class="status" aria-live="polite"></p>
</main>|}

let round_screen_html =
  {|<main class="game">
  <header>
    <h1><img class="logo" src="/static/img/camel.svg" alt="" /> Camillion</h1>
    <p id="progress"></p>
  </header>|}
  ^ scene_html
  ^ {|<section class="panel" id="panel">
    <h2 id="prompt"></h2>
    <div class="timer"><div id="timer-bar"></div></div>
    <p id="timer-text"></p>
    <form id="answer-form" autocomplete="off">
      <input id="answer" type="text" placeholder="Type your answer"
        autocapitalize="off" spellcheck="false" />
      <button id="submit" class="primary" type="submit">Lift off</button>
    </form>
  </section>
</main>|}

let draw_timer ~elapsed =
  let limit = Scoring.time_limit_seconds in
  let remaining = Float.max 0. (limit -. elapsed) in
  let colour = if remaining <= 5. then "#e0523c" else "#2fb5a0" in
  set_style "timer-bar"
    (Printf.sprintf "width:%.1f%%;background:%s"
       (100. *. remaining /. limit)
       colour);
  set_text "timer-text" (Printf.sprintf "%d s" (int_of_float (ceil remaining)))

type reply =
  | Typed of string * float  (** the answer text and seconds taken *)
  | Out_of_time

(* Resolves once the full time limit has passed. *)
let rec countdown ~start =
  let elapsed = now () -. start in
  if elapsed >= Scoring.time_limit_seconds then (
    draw_timer ~elapsed:Scoring.time_limit_seconds;
    Lwt.return Out_of_time)
  else (
    draw_timer ~elapsed;
    let* () = Lwt_js.sleep 0.1 in
    countdown ~start)

(* Resolves when the player submits a non-blank answer. *)
let rec wait_for_answer ~start =
  let* event = Lwt_js_events.submit (answer_form ()) in
  Dom.preventDefault event;
  let text = String.trim (Js.to_string (answer_input ())##.value) in
  if text = "" then wait_for_answer ~start
  else Lwt.return (Typed (text, now () -. start))

(* Whichever finishes first wins; [Lwt.pick] cancels the other. *)
let ask ~start = Lwt.pick [ countdown ~start; wait_for_answer ~start ]

(* Messages about an answer appear on the camel scene, so the answer panel keeps
   the same size from one prompt to the next. *)
let show_feedback html = set_html "toast" html

(* The panel's one button doubles as the way forward: "Lift off" while a prompt
   is open, then "Next prompt" (or "Try again") in the same place. Plays [label]
   on the button, waits for a click, then puts "Lift off" back. *)
let wait_for_button label =
  set_text "submit" label;
  set_attr "submit" "type" "button";
  (match Dom_html.getElementById_coerce "submit" Dom_html.CoerceTo.button with
  | Some button -> button##.disabled := Js.bool false
  | None -> ());
  let* _ = Lwt_js_events.click (by_id "submit") in
  set_text "submit" "Lift off";
  set_attr "submit" "type" "submit";
  (* Off until the next prompt (or the retry's reply) is ready for an answer. *)
  set_form_enabled false;
  Lwt.return_unit

let outcome_html ~answer ~balloons = function
  | Scoring.Correct tier ->
      Printf.sprintf
        {|<p class="result tier-%s"><strong>%s</strong> &mdash; %s<br />
        +%d miles &middot; +%d balloons</p>|}
        (Api.tier_to_string tier) (escape answer)
        (escape (Present.tier_label tier))
        (Scoring.miles_for_tier tier)
        balloons
  | Scoring.Incorrect ->
      {|<p class="result miss">Not on our list for this prompt. +0 miles</p>|}
  | Scoring.Timed_out ->
      {|<p class="result miss">Time&rsquo;s up! +0 miles</p>|}

(* Sends one answer, offering a retry if the server cannot be reached. The
   seconds already taken stay fixed, so a failed request costs no time. *)
let rec check_answer (prompt : Api.prompt_view) text ~elapsed_seconds =
  show_feedback {|<p class="status">Checking&hellip;</p>|};
  let* result = post_answer ~prompt_id:prompt.id ~text ~elapsed_seconds in
  match result with
  | Ok response -> Lwt.return response
  | Error message ->
      show_feedback
        (Printf.sprintf {|<p class="result miss">%s</p>|} (escape message));
      let* () = wait_for_button "Try again" in
      check_answer prompt text ~elapsed_seconds

(* What happened on one prompt, kept for the stats on the results screen. *)
type record = {
  outcome : Scoring.outcome;
  answer : string;  (** the canonical answer; empty if there was none *)
  seconds : float;
  gained : int;  (** balloons earned *)
}

(* Plays the prompts one at a time. Each prompt is its own lift-off: the camel
   rises by that answer alone and comes back to the sand before the next prompt,
   while the round's total still adds up in [round]. [records] are the results
   so far, latest first. *)
let rec play ~label ~total ~records round =
  match Engine.current_prompt round with
  | None -> Lwt.return (round, List.rev records)
  | Some (prompt : Api.prompt_view) -> (
      set_text "progress"
        (Printf.sprintf "%s \u{00B7} %d/%d \u{00B7} %d mi" label
           (List.length records + 1)
           total (Engine.altitude round));
      set_text "prompt" prompt.Api.text;
      show_feedback "";
      (answer_input ())##.value := Js.string "";
      set_form_enabled true;
      (answer_input ())##focus;
      let start = now () in
      (* A miss does not end the prompt: the player may try again, and the clock
         keeps running from [start]. A match or the timeout ends it. *)
      let rec attempt () =
        let* reply = ask ~start in
        set_form_enabled false;
        match reply with
        | Out_of_time -> Lwt.return (Scoring.time_limit_seconds, None, "", 0)
        | Typed (text, elapsed) -> (
            let* response = check_answer prompt text ~elapsed_seconds:elapsed in
            match response with
            | Api.Matched { answer; tier; balloons = gained; _ } ->
                Lwt.return (elapsed, Some tier, answer, gained)
            | Api.Timed_out ->
                Lwt.return (Scoring.time_limit_seconds, None, "", 0)
            | Api.No_match ->
                show_feedback
                  (Printf.sprintf
                     {|<p class="result miss">&ldquo;%s&rdquo; is not on our list. Try another answer!</p>|}
                     (escape text));
                (answer_input ())##.value := Js.string "";
                set_form_enabled true;
                (answer_input ())##focus;
                attempt ())
      in
      let* elapsed_seconds, matched_tier, answer, gained = attempt () in
      match Engine.submit ~elapsed_seconds ~matched_tier round with
      | None -> Lwt.return (round, List.rev records)
      | Some (outcome, round) ->
          let lift_miles =
            match matched_tier with
            | Some tier -> Scoring.miles_for_tier tier
            | None -> 0
          in
          let* () = !landing in
          update_scene ~shown:(Engine.altitude round) ~miles:lift_miles
            ~balloons:gained ();
          let next_label =
            if Engine.current_prompt round = None then "See results"
            else "Next prompt"
          in
          show_feedback (outcome_html ~answer ~balloons:gained outcome);
          let* () = wait_for_button next_label in
          show_feedback "";
          let record = { outcome; answer; seconds = elapsed_seconds; gained } in
          (* Back to the sand for the next prompt; after the last one the camel
             stays up for the results screen. *)
          if Engine.current_prompt round <> None && lift_miles > 0 then
            descend ~shown:(Engine.altitude round) ();
          play ~label ~total ~records:(record :: records) round)

(* ---------- Results: stats, share and what to do next ---------- *)

let stat_html label value =
  Printf.sprintf {|<div class="stat"><dt>%s</dt><dd>%s</dd></div>|} label value

(* The rarest correct answer: the one worth the most miles (the first of any
   tie). *)
let rarest records =
  List.fold_left
    (fun best r ->
      match (r.outcome, best) with
      | Scoring.Correct tier, None -> Some (tier, r.answer)
      | Scoring.Correct tier, Some (best_tier, _)
        when Scoring.miles_for_tier tier > Scoring.miles_for_tier best_tier ->
          Some (tier, r.answer)
      | _ -> best)
    None records

let fastest records =
  List.fold_left
    (fun best r ->
      match (r.outcome, best) with
      | Scoring.Correct _, None -> Some r.seconds
      | Scoring.Correct _, Some s when r.seconds < s -> Some r.seconds
      | _ -> best)
    None records

let stats_html records =
  let total = List.length records in
  let correct =
    List.length
      (List.filter
         (fun r ->
           match r.outcome with
           | Scoring.Correct _ -> true
           | _ -> false)
         records)
  in
  let balloons = List.fold_left (fun sum r -> sum + r.gained) 0 records in
  let rarest_text =
    match rarest records with
    | None -> "&mdash;"
    | Some (tier, answer) ->
        Printf.sprintf "%s (%s)" (escape answer)
          (escape (Present.tier_label tier))
  in
  let fastest_text =
    match fastest records with
    | None -> "&mdash;"
    | Some s -> Printf.sprintf "%.1f s" s
  in
  String.concat ""
    [
      {|<dl class="stats">|};
      stat_html "ANSWERED" (Printf.sprintf "%d of %d" correct total);
      stat_html "BALLOONS" (string_of_int balloons);
      stat_html "RAREST FIND" rarest_text;
      stat_html "FASTEST" fastest_text;
      {|</dl>|};
    ]

(* The text to copy: the usual share row, then the seed so a friend can play the
   same round. *)
let share_text ~seed ~altitude outcomes =
  Present.share_text ~altitude outcomes ^ Printf.sprintf "\nSeed: %d" seed

let results_html ~seed ~altitude ~outcomes ~records =
  Printf.sprintf
    {|<div class="results">
      <h2>Flight complete</h2>
      <p class="big">%d miles &middot; %s</p>%s
      <pre id="share">%s</pre>
      <p class="hint">Seed <strong>%d</strong>: enter it on the start screen to
      play this same round again, or send it to a friend.</p>
      <div class="actions">
        <button id="copy" class="secondary">Copy result</button>
        <button id="new-challenge" class="primary">New challenge</button>
        <button id="home" class="secondary">Back to start</button>
      </div>
      <p id="copy-note" class="status" aria-live="polite"></p>
    </div>|}
    altitude
    (escape (Present.round_zone_name ~prompts:(List.length records) altitude))
    (stats_html records)
    (escape (share_text ~seed ~altitude outcomes))
    seed

(* Puts the share text on the clipboard and tells the player what happened. The
   clipboard is missing on pages that are not secure, and the browser may refuse
   it, so both failures end with a note to copy the text by hand. *)
let copy_text text =
  let by_hand () = set_text "copy-note" "Select the text above and copy it." in
  let navigator = Js.Unsafe.get Dom_html.window (Js.string "navigator") in
  let clipboard : Js.Unsafe.any Js.optdef =
    Js.Unsafe.get navigator (Js.string "clipboard")
  in
  match Js.Optdef.to_option clipboard with
  | None -> by_hand ()
  | Some clipboard ->
      let promise =
        Js.Unsafe.meth_call clipboard "writeText"
          [| Js.Unsafe.inject (Js.string text) |]
      in
      let copied _ = set_text "copy-note" "Copied! Paste it anywhere." in
      let refused _ = by_hand () in
      ignore
        (Js.Unsafe.meth_call promise "then"
           [|
             Js.Unsafe.inject (Js.wrap_callback copied);
             Js.Unsafe.inject (Js.wrap_callback refused);
           |])

type next =
  | New_challenge
  | Back_to_start

let rec copy_loop text =
  let* _ = Lwt_js_events.click (by_id "copy") in
  copy_text text;
  copy_loop text

(* Waits for one of the two ways off the results screen. The copy button can be
   pressed any number of times meanwhile. *)
let results_choice share =
  Lwt.pick
    [
      (let* _ = Lwt_js_events.click (by_id "new-challenge") in
       Lwt.return New_challenge);
      (let* _ = Lwt_js_events.click (by_id "home") in
       Lwt.return Back_to_start);
      copy_loop share;
    ]

(* A fresh seed for a "New challenge": a different round on every press. *)
(* Always nine digits, so a challenge seed can't be confused with a date. *)
let fresh_seed () =
  100_000_000 + int_of_float (Js.to_float Js.math##random *. 899_999_999.)

(* Waits for the player to start a round, either today's (the Start button) or
   one they type in (the seed box), then loads it. A problem is shown on the
   start screen and the player can try again. *)
let rec choose_round () =
  let todays =
    let* _ = Lwt_js_events.click (by_id "start") in
    Lwt.return (Ok (daily_seed ()))
  in
  let typed =
    let* event = Lwt_js_events.submit (seed_form ()) in
    Dom.preventDefault event;
    Lwt.return
      (match
         seed_of_text (String.trim (Js.to_string (seed_input ())##.value))
       with
      | Ok seed -> Ok seed
      | Error message -> Error message)
  in
  let* chosen = Lwt.pick [ todays; typed ] in
  match chosen with
  | Error message ->
      set_text "start-status" message;
      choose_round ()
  | Ok seed -> (
      set_text "start-status" "Loading the prompts\xe2\x80\xa6";
      let* loaded = load_round ~seed () in
      match loaded with
      | Ok (_ :: _ as prompts) -> Lwt.return (seed, prompts)
      | Ok [] ->
          set_text "start-status" "The server has no prompts yet.";
          choose_round ()
      | Error message ->
          set_text "start-status" message;
          choose_round ())

let rec start_screen () =
  set_html "app" (start_screen_html ());
  let* seed, prompts = choose_round () in
  play_round ~seed prompts

and play_round ~seed prompts =
  let total = List.length prompts in
  set_html "app" round_screen_html;
  reset_scene ();
  update_scene ~miles:0 ~balloons:0 ();
  let* round, records =
    play ~label:(seed_label seed) ~total ~records:[] (Engine.start prompts)
  in
  let altitude = Engine.altitude round in
  let outcomes = List.map (fun r -> r.outcome) records in
  (* The camel finishes where the whole round took it, not where the last answer
     left it: the sky, height and balloons for the total altitude, up to the
     rocket in the starry sky for a round that ends in space. *)
  let* () = !landing in
  update_backdrop
    ~miles:(Present.round_scene_miles ~prompts:total altitude)
    ~shown:altitude ();
  update_vehicle
    ~miles:(Present.round_scene_miles ~prompts:total altitude)
    ~balloons:(List.fold_left (fun n r -> n + r.gained) 0 records);
  set_text "progress" "Round complete";
  set_html "panel" (results_html ~seed ~altitude ~outcomes ~records);
  after_results (share_text ~seed ~altitude outcomes)

and after_results share =
  let* choice = results_choice share in
  match choice with
  | Back_to_start -> start_screen ()
  | New_challenge -> (
      set_text "copy-note" "Loading a new challenge\xe2\x80\xa6";
      let seed = fresh_seed () in
      let* loaded = load_round ~seed () in
      match loaded with
      | Ok (_ :: _ as prompts) -> play_round ~seed prompts
      | Ok [] ->
          set_text "copy-note" "The server has no prompts yet.";
          after_results share
      | Error message ->
          set_text "copy-note" message;
          after_results share)

let () = Lwt.async start_screen
