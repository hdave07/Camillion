(* rarity.ml

   Owner: Roma (primary), Harini (secondary)

   Combines player answer counts with wikipedia page views

   See docs/ARCHITECTURE.md. *)

(** Number of imaginary player responses contributed by Wikipedia. Each prompt
    receives a total of 10 Wikipedia pseudo-counts. *)

let wikipedia_pseudo_count = 10.0

type answer_count = {
  answer : string;
  player_count : int; (*how many users put this answer in*)
  prior_share : float; (*wikipedia page clicks*)
}

type blended_answer = {
  answer : string;
  blended_count : float;
  frequency : float;
}

type answer_with_tier = {
  answer : string;
  blended_count : float;
  frequency : float;
  tier : Tier.t;
}

(** [validate answers] checks whether the input data can be used for blending.

    Returns [Ok ()] if:
    - The answer list is not empty.
    - Every player count is nonnegative.
    - Every prior share is finite and between 0 and 1.
    - The prior shares sum to 1, within a small tolerance.

    Returns [Error message] if any condition is violated. *)
let validate (answers : answer_count list) : (unit, string) result =
  let rec check_answers = function
    | [] -> Ok ()
    | answer :: rest ->
        if answer.player_count < 0 then Error "Player counts cannot be negative"
        else if
          Float.is_nan answer.prior_share
          || Float.is_infinite answer.prior_share
          || answer.prior_share < 0.0 || answer.prior_share > 1.0
        then Error "Prior shares must be between 0 and 1"
        else check_answers rest
  in
  match answers with
  | [] -> Error "Cannot blend an empty answer list"
  | _ -> (
      match check_answers answers with
      | Error message -> Error message
      | Ok () ->
          let total_share =
            List.fold_left
              (fun total answer -> total +. answer.prior_share)
              0.0 answers
          in
          if total_share <= 0.0 then
            Error "Total Wikipedia prior share must be greater than 0"
          else if abs_float (total_share -. 1.0) > 0.000001 then
            Error "Wikipedia prior shares must sum to 1"
          else Ok ())

(** [blend answers] combines player answer counts with Wikipedia popularity data
    to calculate a blended count and frequency for each answer.

    Each prompt contributes [wikipedia_pseudo_count] imaginary responses,
    distributed among its answers according to their [prior_share].

    The blended count is the player count plus the Wikipedia pseudo-count. The
    frequency is the blended count divided by the total blended count.

    Returns [Ok results] if the inputs pass validation, or [Error message] if
    they are invalid. *)
let blend (answers : answer_count list) : (blended_answer list, string) result =
  match validate answers with
  | Error message -> Error message
  | Ok () ->
      let total_players =
        List.fold_left
          (fun total answer -> total + answer.player_count)
          0 answers
      in
      let total_count = float_of_int total_players +. wikipedia_pseudo_count in
      let results =
        List.map
          (fun answer ->
            let wikipedia_count =
              wikipedia_pseudo_count *. answer.prior_share
            in
            let blended_count =
              float_of_int answer.player_count +. wikipedia_count
            in
            {
              answer = answer.answer;
              blended_count;
              frequency = blended_count /. total_count;
            })
          answers
      in
      Ok results

(** [tier_for_percentile percentile] determines the rarity tier for an answer
    based on its percentile among all answers.

    Answers are ranked from most common to rarest. *)
let tier_for_percentile percentile =
  if percentile < 0.20 then Tier.Sand
  else if percentile < 0.40 then Tier.Breeze
  else if percentile < 0.60 then Tier.Updraft
  else if percentile < 0.80 then Tier.JetStream
  else if percentile < 0.95 then Tier.OneInACamillion
  else Tier.Interstellar

(** [assign_tiers answers] assigns a rarity tier to each blended answer.

    Answers are ranked by frequency, from most common to rarest. The percentile
    thresholds determine each answer's tier.

    Answers with equal frequencies receive the same tier. The returned list
    preserves the original input order.

    Returns [Ok results] if the input is not empty, or [Error message] if the
    input list is empty. *)
let assign_tiers (answers : blended_answer list) :
    (answer_with_tier list, string) result =
  match answers with
  | [] -> Error "Cannot assign tiers to an empty answer list"
  | _ ->
      let total = List.length answers in

      (* Keep track of original positions so we can restore input order. *)
      let indexed_answers =
        List.mapi (fun index answer -> (index, answer)) answers
      in

      (* Sort from most common to rarest. *)
      let sorted_answers =
        List.stable_sort
          (fun (_, (left : blended_answer)) (_, (right : blended_answer)) ->
            Float.compare right.frequency left.frequency)
          indexed_answers
      in

      (* Assign one tier to each group of answers with equal frequencies. *)
      let rec assign_groups start (sorted : (int * blended_answer) list) :
          (int * answer_with_tier) list =
        match sorted with
        | [] -> []
        | (first_index, first_answer) :: rest ->
            let rec collect_ties (frequency : float)
                (group : (int * blended_answer) list)
                (remaining : (int * blended_answer) list) :
                (int * blended_answer) list * (int * blended_answer) list =
              match remaining with
              | (index, answer) :: tail when answer.frequency = frequency ->
                  collect_ties frequency ((index, answer) :: group) tail
              | _ -> (List.rev group, remaining)
            in

            let group, remaining =
              collect_ties first_answer.frequency
                [ (first_index, first_answer) ]
                rest
            in

            let group_end = start + List.length group in

            let percentile =
              float_of_int (start + group_end) /. (2.0 *. float_of_int total)
            in

            let tier = tier_for_percentile percentile in

            let assigned : (int * answer_with_tier) list =
              List.map
                (fun (index, (answer : blended_answer)) ->
                  ( index,
                    ({
                       answer = answer.answer;
                       blended_count = answer.blended_count;
                       frequency = answer.frequency;
                       tier;
                     }
                      : answer_with_tier) ))
                group
            in

            assigned @ assign_groups group_end remaining
      in

      let assigned = assign_groups 0 sorted_answers in

      (* Restore the original order of the answers. *)
      let original_order =
        List.sort (fun (left, _) (right, _) -> compare left right) assigned
      in

      Ok (List.map snd original_order)
