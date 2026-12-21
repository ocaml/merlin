(** The mbrowse algorithm abstracted over the node folding function *)

open Std

module type Node = sig
  type node

  val fold_node : (node -> 'acc -> 'acc) -> node -> 'acc -> 'acc

  val node_real_loc : Warnings.loc -> node -> Warnings.loc
  val node_merlin_loc : Warnings.loc -> node -> Warnings.loc

  val has_attr : name:string -> node -> bool
end

module type S = sig
  type node
  type t = node list

  val fold_node : (node -> 'acc -> 'acc) -> node -> 'acc -> 'acc
  val node_loc : node -> Warnings.loc
  val node_merlin_loc : node -> Warnings.loc
  val leaf_node : t -> node

  module Tie_breaker2 : sig
    type tie_break = Prefer_first | Prefer_second
    type t = node -> node -> tie_break option
  end

  val enclosing : ?disambiguate:Tie_breaker2.t -> Lexing.position -> node -> t

  val deepest_before :
    ?disambiguate:Tie_breaker2.t -> Lexing.position -> node -> t

  val range_enclosing :
    start:Lexing.position -> stop:Lexing.position -> node -> t
end

module Make (Node : Node) = struct
  include Node

  type t = node list

  let approximate_loc get_loc node =
    let loc = get_loc Location.none node in
    if loc == Location.none then
      let rec aux node acc =
        let loc = get_loc Location.none node in
        if loc != Location.none then Location_aux.union loc acc
        else fold_node aux node acc
      in
      aux node Location.none
    else loc

  let node_loc node = approximate_loc node_real_loc node
  let node_merlin_loc node = approximate_loc node_merlin_loc node
  let is_hidden node = has_attr ~name:"merlin.hide" node
  let is_focus node = has_attr ~name:"merlin.focus" node
  let leaf_node = List.hd

  (** This function will output the set of all branches, each forming a
      genealogy list of nodes with location containing the cursor. Ignores
      hidden nodes, and prioritizes focused ones. *)
  let select_leafs pos root =
    let branches = ref [] in
    let rec select_child branch node has_selected =
      let loc = node_merlin_loc node in
      if Location_aux.compare_pos pos loc = 0 && not (is_hidden node) then (
        traverse (node :: branch);
        true)
      else has_selected
    and traverse branch =
      (* [traverse]: Given a "genealogy list" prefix, adds to [!branches] all
         the ways we can extend it. *)
      let node = leaf_node branch in
      if is_focus node then (
        (* Whenever we find a focus we trim the branches found so far. Last
           focus will win! *)
        branches := [];
        let has_leaves =
          (* Recursive part: Calls [traverse] on every direct child of [node]
             that contains the cursor *)
          fold_node (select_child branch) node false
        in
        if not has_leaves then branches := [ branch ];
        raise Exit)
      else if not (is_hidden node) then
        let has_leaves =
          (* Recursive part: Calls [traverse] on every direct child of [node]
             that contains the cursor *)
          fold_node (select_child branch) node false
        in
        if not has_leaves then branches := branch :: !branches
    in
    (try traverse [ root ] with Exit -> ());
    !branches

  (* Named with a 2 to avoid the epic error:

     {{
     Error: Illegal shadowing of included module Tie_breaker/2 by Tie_breaker.
     The value compare has no valid type if Tie_breaker/2 is shadowed.
     }}

     when doing an [module Tie_breaker = struct include Tie_breaker ... end]
  *)
  module Tie_breaker2 = struct
    type tie_break = Prefer_first | Prefer_second

    type t = node -> node -> tie_break option
  end

  let compare_locations ?tie_break pos l1 l2 =
    let t2_first = 1 in
    let t1_first = -1 in
    match
      (Location_aux.compare_pos pos l1, Location_aux.compare_pos pos l2)
    with
    (* Cursor inside both locations: favor non-ghost, fallback to user-provided
     tie-break, fallback to being closer to the end *)
    | 0, 0 ->
      begin match (tie_break, l1.Location.loc_ghost, l2.Location.loc_ghost) with
      | _, true, false -> 1
      | _, false, true -> -1
      | Some Tie_breaker2.Prefer_first, _, _ -> t1_first
      | Some Prefer_second, _, _ -> t2_first
      | _ -> Lexing.compare_pos l1.Location.loc_end l2.Location.loc_end
      end
    (* Cursor inside one location: it has priority *)
    | 0, _ -> t1_first
    | _, 0 -> t2_first
    (* Cursor outside locations: favor before *)
    | n, m when n > 0 && m < 0 -> t1_first
    | n, m when m > 0 && n < 0 -> t2_first
    (* Cursor is after both, select the closest one *)
    | _, _ -> Lexing.compare_pos l2.Location.loc_end l1.Location.loc_end

  (** Given a list of genealogy lists, take the "best" one by comparing the
      leafs. *)
  let best_branch ?disambiguate pos = function
    | [] -> []
    | init :: xs ->
      let f acc x =
        let node1 = leaf_node acc and node2 = leaf_node x in
        let tie_break =
          Option.bind
            ~f:(fun disambiguate -> disambiguate node1 node2)
            disambiguate
        in
        if
          compare_locations ?tie_break pos (node_loc node1) (node_loc node2)
          <= 0
        then acc
        else x
      in
      List.fold_left ~f ~init xs

  let enclosing ?disambiguate pos root =
    best_branch ?disambiguate pos (select_leafs pos root)

  let deepest_before ?disambiguate pos roots =
    match enclosing ?disambiguate pos roots with
    | [] -> []
    | root ->
      let rec aux path =
        let node0 = leaf_node path in
        let loc0 = node_merlin_loc node0 in
        let select_candidate node acc =
          let loc = node_merlin_loc node in
          if
            path == root
            || Location_aux.compare_pos pos loc = 0
            || Lexing.compare_pos loc.Location.loc_end loc0.Location.loc_end = 0
          then
            match acc with
            | Some (loc', node') ->
              let tie_break =
                Option.bind
                  ~f:(fun disambiguate -> disambiguate node node')
                  disambiguate
              in
              if compare_locations ?tie_break pos loc' loc <= 0 then acc
              else Some (loc, node)
            | None -> Some (loc, node)
          else acc
        in
        match fold_node select_candidate node0 None with
        | None -> path
        | Some (_, node) -> aux (node :: path)
      in
      aux root

  let range_enclosing ~start ~stop roots =
    List.filter
      ~f:(fun node ->
        let loc = node_loc node in
        let nstart = loc.loc_start and nend = loc.loc_end in
        let a = Lexing.compare_pos start nstart
        and b = Lexing.compare_pos stop nend in
        a >= 0 && b <= 0)
      (enclosing start roots)
end
