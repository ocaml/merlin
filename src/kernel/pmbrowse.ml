open Std
open! Parsetree
open! Parsebrowse_raw

type node = Parsebrowse_raw.node
type t = node list

let fold_node f node acc = Mbrowse_abstract.fold_node P f node acc

let node_loc = Mbrowse_abstract.node_loc P

(* Fuzzy locations, more likely to locate the appropriate node *)
let node_merlin_loc = Mbrowse_abstract.node_merlin_loc P

let leaf_node = List.hd

module Tie_breaker = struct
  type tie_break = Mbrowse_abstract.Tie_breaker.tie_break =
    | Prefer_first
    | Prefer_second

  type t = node -> node -> tie_break option

  let prefer_expression = Mbrowse_abstract.Tie_breaker.prefer_expression P
end

let enclosing = Mbrowse_abstract.enclosing P

let deepest_before = Mbrowse_abstract.deepest_before P

let range_enclosing = Mbrowse_abstract.range_enclosing P

let of_parsetree = function
  | `Implementation str -> [ Structure str ]
  | `Interface sg -> [ Signature sg ]
