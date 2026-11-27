(** Join the grammars of several files into one, as Menhir does: the definitions
    of a rule given several times in a file, or declared [%public] in several
    files, are merged into a single rule, and private rules defined in several
    files are renamed apart. *)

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

(** [fresh taken x] is [x] if it is not [taken], or else the first [x1], [x2],
    ... which is not, as Menhir does. *)
let fresh taken x =
  let rec next n =
    let y = x ^ string_of_int n in
    if mem y taken then next (n + 1) else y
  in
  if mem x taken then next 1 else x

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

(** [file_prefix file] is the prefix Menhir gives to the renamed private rules
    of [file]. *)
let file_prefix file =
  String.map
    (function ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9') as c -> c | _ -> '_')
    (Filename.remove_extension file)

(** Rename, as Menhir does, the private rules of a file which are also defined
    in another file, along with their references in that file. *)
let rename_private files =
  let names = map (fun (_, rs) -> map (fun r -> r.name) rs) files in
  let clashing i rs =
    let elsewhere x =
      exists Fun.id (mapi (fun j ns -> j <> i && mem x ns) names)
    in
    filter (fun r -> (not r.public) && elsewhere r.name) rs
    |> map (fun r -> r.name)
    |> sort_uniq String.compare
  in
  let rename (taken, specs) (i, (file, rs)) =
    let add (taken, s) x =
      let y = fresh taken (file_prefix file ^ "_" ^ x) in
      (y :: taken, (x, y) :: s)
    in
    let taken, s = fold_left add (taken, []) (clashing i rs) in
    let rename_rule r =
      let visible = filter (fun (x, _) -> not (mem x r.params)) s in
      {
        r with
        name = Option.value (assoc_opt r.name s) ~default:r.name;
        groups = map (rename_group visible) r.groups;
      }
    in
    (taken, map rename_rule rs :: specs)
  in
  let indexed = mapi (fun i f -> (i, f)) files in
  rev (snd (fold_left rename (concat names, []) indexed))

module M = Map.Make (struct
  type t = string * int option

  let compare = Stdlib.compare
end)

(** Join the grammars, given with their file names in the order of the files. A
    merged rule takes the place of its first definition. *)
let join files =
  let specs = rename_private files in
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
