(** Join the grammars of several files into one, as Menhir does: the definitions
    of a rule given several times in a file, or declared [%public] in several
    files, are merged into a single rule. *)

open Ast
open List

exception Arity_mismatch of string
(** Raised when the definitions of a rule have different numbers of parameters.
*)

(** [rename_actual s a] simultaneously renames the symbols of [a] according to
    the association list [s]. *)
let rec rename_actual s = function
  | Symbol (x, xs) ->
      Symbol (Option.value (assoc_opt x s) ~default:x, map (rename_actual s) xs)
  | Modifier (a, m) -> Modifier (rename_actual s a, m)
  | Anonymous gs -> Anonymous (map (rename_group s) gs)

and rename_group s = map (map (rename_actual s))

(** The symbols a rule refers to, apart from its parameters. *)
let free_symbols r =
  let rec actual acc = function
    | Symbol (x, xs) -> fold_left actual (x :: acc) xs
    | Modifier (a, _) -> actual acc a
    | Anonymous gs -> fold_left group acc gs
  and group acc = fold_left (fold_left actual) acc in
  fold_left group [] r.groups |> filter (fun x -> not (mem x r.params))

(** [fresh taken x] is [x] if it is not [taken], or else the first [x_n] which
    is not. *)
let fresh taken x =
  let rec next n =
    let y = Format.sprintf "%s_%d" x n in
    if mem y taken then next (n + 1) else y
  in
  if mem x taken then next 0 else x

(** [merge first rest] merges the definitions [first :: rest] of a rule. The
    parameters of [first] are kept, unless one of them would capture a symbol of
    another definition, and the parameters of [rest] are renamed accordingly. *)
let merge first = function
  | [] -> first
  | rest ->
      let rs = first :: rest in
      let taken = concat (map free_symbols rs) in
      let params =
        fold_left (fun ps x -> ps @ [ fresh (ps @ taken) x ]) [] first.params
      in
      let renamed r =
        if length r.params <> length params then raise (Arity_mismatch r.name);
        map (rename_group (combine r.params params)) r.groups
      in
      { first with params; groups = concat (map renamed rs) }

module M = Map.Make (struct
  type t = string * int option

  let compare = Stdlib.compare
end)

(** Join the grammars, given in the order of their files. A merged rule takes
    the place of its first definition. *)
let join specs =
  let key i r = (r.name, if r.public then None else Some i) in
  let add (order, defs) (k, r) =
    match M.find_opt k defs with
    | Some (first, rest) -> (order, M.add k (first, r :: rest) defs)
    | None -> (k :: order, M.add k (r, []) defs)
  in
  let tagged = concat (mapi (fun i -> map (fun r -> (key i r, r))) specs) in
  let order, defs = fold_left add ([], M.empty) tagged in
  rev_map
    (fun k ->
      let first, rest = M.find k defs in
      merge first (rev rest))
    order
