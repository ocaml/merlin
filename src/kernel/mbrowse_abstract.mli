module type Node = sig
  type node

  (** [fold_node f node acc] folds on the {e direct} children of [node]. The
      potential recursion inside the node's children will be handled in the
      [Make(Node).{ enclosing; deepest_before; range_enclosing}]. *)
  val fold_node : (node -> 'acc -> 'acc) -> node -> 'acc -> 'acc

  (** [node_real_loc fallback node] gives the location for a node. If the node
      has no loc, fallback to [fallback]. *)
  val node_real_loc : Warnings.loc -> node -> Warnings.loc

  (** Same as {!node_real_loc}, but uses the location stored in [merlin.loc]
      attribute if present. See [[@merlin.loc]] in the [PROTOCOL.md] file. *)
  val node_merlin_loc : Warnings.loc -> node -> Warnings.loc

  (** Some information the mbrowse algorithm needs to choose which node to enter
      are present in attributes, see the [[@merlin.hide]` and `[@merlin.focus]]
      section of the [PROTOCOL.md] file. *)
  val has_attr : name:string -> node -> bool
end

(** The signature of the generic mbrowse algorithm, as produced by {!Make}. *)
module type S = sig
  type node

  (** A list where each node is a direct child of the next one in the
      list. Let's call that a genealogy list (compared to humans, nodes perform
      asexual reproduction, so their genealogy is not a tree). *)
  type t = node list

  (** Re-include node folding (still only direct children)  *)
  val fold_node : (node -> 'acc -> 'acc) -> node -> 'acc -> 'acc

  (** [node_loc node] gives the location for a node. If the node
      has no loc, outputs the location span of its children. *)
  val node_loc : node -> Warnings.loc

  (** Same as [node_loc], but uses the "merlin" location. See
      {!Node.node_merlin_loc}. *)
  val node_merlin_loc : node -> Warnings.loc

  (** The node closest to the cursor. *)
  val leaf_node : t -> node

  (** Some nodes in the tree may share the same, non-ghost, location, while
      being different. One example of this is let-punning:

      {@ocaml[
      let+ x in
      ]}

      Both [x] as an expression and as a pattern share the exact same location.

      This module is about tie-breaking those cases to select the node that we
      want.

      The [2] in the name is because OCaml does not allow to shadow included
      modules the same way it does for values or types. *)
  module Tie_breaker2 : sig
    type tie_break = Prefer_first | Prefer_second

    (** If [f : t], then [f node1 node2] answers:
        - [Some Prefer_first] to select [node1]
        - [Some Prefer_second] to select [node2]
        - [None] to let the default disambiguation mechanism break the tie. *)
    type t = node -> node -> tie_break option
  end

  (** [enclosing], given a location and a root node, returns the longest
      {{!t}genealogy list} where each node the location.

      [~disambiguate] is used whenever two sibling nodes include the
      cursor. Without it, heuristic does the choice.

      It is mostly used to get the nodes at the cursor position. *)
  val enclosing : ?disambiguate:Tie_breaker2.t -> Lexing.position -> node -> t

  (** [deepest_before pos root] returns the {{!t}genealogy list} [ further_down @ [ node
      ] @ enclosing pos root] where:

      - [node] is the "rightmost" node before the leaf of the enclosing list
      - Each node in [further_down] shares its ending with [node].

      Suppose for instance that the cursor is on whitespace as here:

      {@ocaml[
      let _ = (1 + 2 * f 3  █  ) + 1
      ]}

      The [enclosing] genealogy leaf is [(1 + 2 * f 3 █ )] (no child of it
      contains the cursor). [node] is [2 * f 3], the "rightmost" child before
      the cursor, and [further_down] is [[3; f 3]]: the deepest genealogy with
      each node ending where [node] ends. *)
  val deepest_before :
    ?disambiguate:Tie_breaker2.t -> Lexing.position -> node -> t

  (** [range_enclosing] is {!enclosing} where each node contains not only a
      position, but a whole range. *)
  val range_enclosing :
    start:Lexing.position -> stop:Lexing.position -> node -> t
end

module Make : (Node : Node) -> S with type node = Node.node
