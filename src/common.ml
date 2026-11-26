(** Some common facilities. *)

(** Find a rule by its left-hand side (name) in the grammar. *)
let find_rule r rules =
  let open ExtendedAst in
  List.find_opt (fun { name; _ } -> name = r) rules

(** The signature for the set of symbols appearing in a grammar. *)
module type SYMBOLS = sig
  type t
  (** The set of symbols. *)

  val empty : t
  (** The empty set. *)

  val def_term : string -> t -> t
  (** Add a terminal to the symbols. *)

  val def_non_term : string -> t -> t
  (** Add a non terminal to the symbols *)

  val def_fun : string -> string list -> t -> t
  (** Add a functional non terminal along with its parameters to the symbols. *)

  val remove : string -> t -> t
  (** Remove a symbol, e.g. to let a rule's parameters shadow global symbols. *)

  val terminals : t -> string list
  (** Get the list of terminals. *)

  val non_terminals : t -> string list
  (** Get the list of non terminals. *)

  val functionals : t -> (string * string list) list
  (** Get the list of functional non terminals. *)

  val defined : t -> (string * string list) list
  (** Get the list of "defined" symbols, that is both non terminals and
      functional non terminals. *)

  val is_term : string -> t -> bool
  (** Test if the given symbol is a terminal. *)

  val is_non_term : string -> t -> bool
  (** Test if the given symbol is a non terminal. *)

  val is_defined : string -> t -> string list option
  (** Test if the given symbol is "defined" and returns its parameters. See
      {!defined}. *)

  val is_symbol : string -> t -> bool
  (** Test if the given symbol actually appears as a symbol. *)
end

(** The actual implementation for the set of symbols, see {!SYMBOLS}. *)
module Symbols : SYMBOLS = struct
  (** The set of symbols is implemented by a map from identifiers to {!symbols}
  *)

  module M = Map.Make (String)

  type t = symbol M.t
  and symbol = Terminal | NonTerminal | Fun of string list

  (** See {!SYMBOLS.empty}. *)
  let empty = M.empty

  (** An internal helper to add a symbol. *)
  let add a x = M.add x a

  (** See {!SYMBOLS.def_term}. *)
  let def_term = add Terminal

  (** See {!SYMBOLS.def_non_term}. *)
  let def_non_term = add NonTerminal

  (** See {!SYMBOLS.def_fun}. *)
  let def_fun x xs = add (Fun xs) x

  (** See {!SYMBOLS.remove}. *)
  let remove = M.remove

  (** See {!SYMBOLS.terminals}. *)
  let terminals m =
    List.(
      filter_map (function s, Terminal -> Some s | _ -> None) (M.bindings m))

  (** See {!SYMBOLS.non_terminals}. *)
  let non_terminals m =
    List.(
      filter_map
        (function s, NonTerminal -> Some s | _ -> None)
        (M.bindings m))

  (** See {!SYMBOLS.functionals}. *)
  let functionals m =
    List.(
      filter_map
        (function s, Fun xs -> Some (s, xs) | _ -> None)
        (M.bindings m))

  (** See {!SYMBOLS.defined}. *)
  let defined m =
    List.(
      filter_map
        (function
          | _, Terminal -> None
          | s, NonTerminal -> Some (s, [])
          | s, Fun xs -> Some (s, xs))
        (M.bindings m))

  (** See {!SYMBOLS.is_term}. *)
  let is_term x m =
    try
      begin match M.find x m with Terminal -> true | _ -> false
      end
    with Not_found -> false

  (** See {!SYMBOLS.is_non_term}. *)
  let is_non_term x m =
    try
      begin match M.find x m with NonTerminal -> true | _ -> false
      end
    with Not_found -> false

  (** See {!SYMBOLS.is_defined}. *)
  let is_defined x m =
    try
      begin match M.find x m with
      | NonTerminal -> Some []
      | Fun xs -> Some xs
      | _ -> None
      end
    with Not_found -> None

  (** See {!SYMBOLS.is_symbol}. *)
  let is_symbol x m = M.mem x m
end
