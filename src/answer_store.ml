(* answer_store.ml

   Owner: Teju (primary), Meira (secondary)

   Implementation of Answer_store. *)

module Smap = Map.Make (String)

(* prompt id -> canonical answer -> count *)
type t = int Smap.t Smap.t

let empty = Smap.empty

let answers_of t prompt_id =
  Option.value (Smap.find_opt prompt_id t) ~default:Smap.empty

let count t ~prompt_id ~answer =
  Option.value (Smap.find_opt answer (answers_of t prompt_id)) ~default:0

let record t ~prompt_id ~answer =
  let answers = answers_of t prompt_id in
  Smap.add prompt_id
    (Smap.add answer (count t ~prompt_id ~answer + 1) answers)
    t

let total t ~prompt_id =
  Smap.fold (fun _ n acc -> acc + n) (answers_of t prompt_id) 0

let to_json t =
  `Assoc
    (Smap.bindings t
    |> List.map (fun (prompt_id, answers) ->
        ( prompt_id,
          `Assoc (Smap.bindings answers |> List.map (fun (a, n) -> (a, `Int n)))
        )))

let ( let* ) = Result.bind

(* Fold [f] over a list, stopping at the first error. *)
let rec fold_ok f acc = function
  | [] -> Ok acc
  | x :: rest ->
      let* acc = f acc x in
      fold_ok f acc rest

let of_json = function
  | `Assoc prompts ->
      fold_ok
        (fun t (prompt_id, answers) ->
          match answers with
          | `Assoc answers ->
              fold_ok
                (fun t (answer, n) ->
                  match n with
                  | `Int n when n >= 0 ->
                      let answers = answers_of t prompt_id in
                      Ok (Smap.add prompt_id (Smap.add answer n answers) t)
                  | _ ->
                      Error
                        (Printf.sprintf
                           "count for %S in %S must be a whole number, 0 or \
                            more"
                           answer prompt_id))
                t answers
          | _ ->
              Error
                (Printf.sprintf "answers for %S must be an object" prompt_id))
        empty prompts
  | _ -> Error "answer counts must be a JSON object"
