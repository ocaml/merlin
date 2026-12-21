(* {{{ COPYING *(

     This file is part of Merlin, an helper for ocaml editors

     Copyright (C) 2013 - 2015  Frédéric Bour  <frederic.bour(_)lakaban.net>
                                Thomas Refis  <refis.thomas(_)gmail.com>
                                Simon Castellan  <simon.castellan(_)iuwt.fr>

     Permission is hereby granted, free of charge, to any person obtaining a
     copy of this software and associated documentation files (the "Software"),
     to deal in the Software without restriction, including without limitation the
     rights to use, copy, modify, merge, publish, distribute, sublicense, and/or
     sell copies of the Software, and to permit persons to whom the Software is
     furnished to do so, subject to the following conditions:

     The above copyright notice and this permission notice shall be included in
     all copies or substantial portions of the Software.

     The Software is provided "as is", without warranty of any kind, express or
     implied, including but not limited to the warranties of merchantability,
     fitness for a particular purpose and noninfringement. In no event shall
     the authors or copyright holders be liable for any claim, damages or other
     liability, whether in an action of contract, tort or otherwise, arising
     from, out of or in connection with the software or the use or other dealings
     in the Software.

   )* }}} *)

type node = Browse_raw.node

(** The generic mbrowse algorithm, instantiated on typedtree nodes paired with
    their environment. *)
include Mbrowse_abstract.S with type node := Env.t * node

(** Same as the included [fold_node], with the environment curried. *)
val fold_node :
  (Env.t -> Browse_raw.node -> 'a -> 'a) -> Env.t -> Browse_raw.node -> 'a -> 'a

val node_loc : Browse_raw.node -> Location.t

val node_merlin_loc : Browse_raw.node -> Location.t

val drop_leaf : t -> t option

module Tie_breaker : sig
  include module type of struct
    include Tie_breaker2
  end

  (** Tie-break by preferring expression over other nodes *)
  val prefer_expression : t
end

val select_open_node : t -> (Path.t * Longident.t * t) option

val of_structure : Typedtree.structure -> Env.t * node
val of_signature : Typedtree.signature -> Env.t * node

val of_typedtree :
  [ `Implementation of Typedtree.structure | `Interface of Typedtree.signature ] ->
  Env.t * node

val node_of_binary_part : Env.t -> Cmt_format.binary_part -> node

(** Identify nodes introduced by recovery *)
val is_recovered_expression : Typedtree.expression -> bool

val is_recovered : Browse_raw.node -> bool

(** When an optional argument is applied with labelled syntax
    sugar (~a:v instead of ?a:(Some v)), the frontend will have
    wrapped it in [Some _].
    [optional_label_sugar exp] returns [Some exp'] with the sugar
    removed in that case. *)
val optional_label_sugar :
  Typedtree.expression_desc -> Typedtree.expression option

(** {1 Dump} *)

val print_node : unit -> node -> string
val print : unit -> t -> string
