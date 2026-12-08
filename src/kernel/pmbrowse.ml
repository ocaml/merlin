open! Std
open! Parsetree
open! Parsebrowse_raw

include Mbrowse_abstract.Make (struct
  include Parsebrowse_raw
  let prefer_expression (node1 : node) (node2 : node) :
      Mbrowse_abstract.tie_break option =
    match (node1, node2) with
    | Expression _, Expression _ -> None
    | Expression _, _ -> Some Prefer_first
    | _, Expression _ -> Some Prefer_second
    | _ -> None
end)

let of_parsetree = function
  | `Implementation str -> [ Structure str ]
  | `Interface sg -> [ Signature sg ]
