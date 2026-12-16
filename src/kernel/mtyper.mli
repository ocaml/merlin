(** {1 Result of typechecker}

    [Mtyper] essentially produces a typedtree, but to make sense of it
    the OCaml typechecker need to be in a specific state.

    The [result] type wraps a snapshot of this state with the typedtree to
    ensure correct accesses.
*)

type result

type typedtree =
  [ `Interface of Typedtree.signature | `Implementation of Typedtree.structure ]

type typer_cache_stats =
  | Miss
      (** No matching unit was found in the typer cache (e.g. cold start,
          different filename/merlin options, or changed dependencies). *)
  | Hit of { reused : int; typed : int }
      (** A matching unit was found in the typer cache; [reused] is the number
          of cached items that could be reused (which may be [0]) and [typed] is
          the number of items that had to be typed. *)

type index = Longident.t Location.loc list Shape.Uid.Map.t

val set_index_items :
  (index ->
  Mconfig.t ->
  [ `Impl of Typedtree.structure_item list
  | `Intf of Typedtree.signature_item list ] ->
  index) ->
  unit

val run : Mconfig.t -> Mreader.parsetree -> result

val get_env : ?pos:Msource.position -> result -> Env.t

val get_typedtree : result -> typedtree

val get_index : result -> index

val get_stamp : result -> int

val get_errors : result -> exn list

val initial_env : result -> Env.t

val get_cache_stat : result -> typer_cache_stats

(** Heuristic to find suitable environment to complete / type at given position.
 *  1. Try to find environment near given cursor.
 *  2. Check if there is an invalid construct between found env and cursor :
 *    Case a.
 *      > let x = valid_expr ||
 *      The env found is the right most env from valid_expr, it's a correct
 *      answer.
 *    Case b.
 *      > let x = valid_expr
 *      > let y = invalid_construction||
 *      In this case, the env found is the same as in case a, however it is
 *      preferable to use env from enclosing module rather than an env from
 *      inside x definition.
 *
 *  [disambiguate] argument is used to select the node at cursor when multiple
 *  nodes share the same location.
 *)
val node_at :
  ?disambiguate:Mbrowse.Tie_breaker.t ->
  ?skip_recovered:bool ->
  result ->
  Lexing.position ->
  Mbrowse.t
