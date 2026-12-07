(* matcher.ml

   Owner: Teju (primary), Meira (secondary)

   Implementation of Matcher. *)

type entry = {
  name : string;
  aliases : string list;
  tier : Tier.t;
}

let edit_distance a b =
  let la = String.length a and lb = String.length b in
  (* d.(i).(j) = distance between the first i chars of a and first j of b *)
  let d = Array.make_matrix (la + 1) (lb + 1) 0 in
  for i = 0 to la do
    d.(i).(0) <- i
  done;
  for j = 0 to lb do
    d.(0).(j) <- j
  done;
  for i = 1 to la do
    for j = 1 to lb do
      let cost = if a.[i - 1] = b.[j - 1] then 0 else 1 in
      let best =
        min
          (d.(i - 1).(j) + 1)
          (min (d.(i).(j - 1) + 1) (d.(i - 1).(j - 1) + cost))
      in
      let best =
        if i > 1 && j > 1 && a.[i - 1] = b.[j - 2] && a.[i - 2] = b.[j - 1] then
          min best (d.(i - 2).(j - 2) + 1)
        else best
      in
      d.(i).(j) <- best
    done
  done;
  d.(la).(lb)

let max_typos key =
  let n = String.length key in
  if n <= 4 then 0 else if n <= 8 then 1 else 2

(* Shortest input that step 3 (ending_match) will try: "yen", "sol". *)
let min_ending_length = 3

(* Normalized name and aliases of an entry, without empty strings. *)
let keys e =
  List.map Normalizer.normalize (e.name :: e.aliases)
  |> List.filter (fun k -> k <> "")

(* Smallest accepted distance from [input] to any key of [e], if any. *)
let fuzzy_distance input e =
  List.fold_left
    (fun acc k ->
      let dist = edit_distance input k in
      if dist > max_typos k then acc
      else
        match acc with
        | Some best when best <= dist -> acc
        | _ -> Some dist)
    None (keys e)

(* Best entry among [(dist, e)] pairs: the smallest distance wins, and a tie for
   the smallest distance is ambiguous. *)
let closest candidates =
  match List.stable_sort (fun (d1, _) (d2, _) -> compare d1 d2) candidates with
  | [] -> None
  | [ (_, e) ] -> Some e
  | (d1, e) :: (d2, _) :: _ -> if d1 < d2 then Some e else None

(* The last [n] words of [key], if it has more than [n] words. *)
let last_words n key =
  let words = String.split_on_char ' ' key in
  let extra = List.length words - n in
  if extra <= 0 then None
  else Some (String.concat " " (List.filteri (fun i _ -> i >= extra) words))

(* Smallest accepted distance from [input] to the last words of a key of [e],
   e.g. "robin" against "american robin". *)
let ending_distance input e =
  let n = List.length (String.split_on_char ' ' input) in
  List.fold_left
    (fun acc k ->
      match last_words n k with
      | None -> acc
      | Some tail -> (
          let dist = edit_distance input tail in
          if dist > max_typos tail then acc
          else
            match acc with
            | Some best when best <= dist -> acc
            | _ -> Some dist))
    None (keys e)

(* Step 3: [input] is the end of a longer name ("robin", "roosevelt"). One
   answer ending that way wins; of two, the more common tier wins (Franklin D.
   Roosevelt over Theodore); a tie or three or more is too vague ("adams",
   "hall"). *)
let ending_match entries input =
  if String.length input < min_ending_length then None
  else
    let candidates =
      List.filter_map
        (fun e -> Option.map (fun d -> (d, e)) (ending_distance input e))
        entries
    in
    let best = List.fold_left (fun m (d, _) -> min m d) max_int candidates in
    match List.filter (fun (d, _) -> d = best) candidates with
    | [ (_, e) ] -> Some e
    | [ (_, a); (_, b) ] ->
        (* tiers are declared most common first, so Sand < Breeze < ... *)
        let c = compare a.tier b.tier in
        if c < 0 then Some a else if c > 0 then Some b else None
    | _ -> None

let match_answer entries raw =
  let input = Normalizer.normalize raw in
  if input = "" then None
  else
    match List.find_opt (fun e -> List.mem input (keys e)) entries with
    | Some e -> Some e
    | None -> (
        let fuzzy =
          List.filter_map
            (fun e -> Option.map (fun d -> (d, e)) (fuzzy_distance input e))
            entries
        in
        (* If [input] is exactly the end of some answer's own name ("mario"
           in "Paper Mario"), that is what the player typed on purpose: a typo
           match to a different answer ("Wario") must not win, so go to step
           3. Only names count here, not aliases, which can be noisy. *)
        let exact_ending =
          List.exists
            (fun e ->
              ending_distance input { e with aliases = [] } = Some 0)
            entries
        in
        match fuzzy with
        | [] -> ending_match entries input
        | _ when exact_ending -> ending_match entries input
        | _ -> closest fuzzy)
