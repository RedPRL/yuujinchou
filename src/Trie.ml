open Bwd
open Bwd.Infix

type seg = string
type path = seg list
type bwd_path = seg bwd

module SegMap = Map.Make (String)

type 'a data_node = {
  root : 'a option;
  children : 'a data_node SegMap.t;
  child_count : int;
}

type 'a tag_node = {
  tag_root : 'a option;
  tag_default_child : 'a option;
  tag_children : 'a tag_node SegMap.t;
  tag_child_count : int;
}

type ('data, 'tag) node = 'data data_node * 'tag tag_node
(*
  Invariants:
  1. t.tag_children must be a subset of d.children
  2. t.tag_root must be used by d.root
  3. t.tag_default_child must be used by some d.children
  4. child_count and tag_child_count are the sizes of their respective maps.
     Comparing them tells us in constant time whether any child uses the default.

  Non-invariants:
  1. The tag trie need not be minimum.
  2. This module prefers removing tag_default_child.
*)

type ('data, 'tag) t = ('data, 'tag) node option

let empty : _ t = None

let is_empty : _ t -> bool = Option.is_none

let[@inline] non_empty (n : _ node) : _ t = Some n

(** {1 Making (non-empty) trees} *)

let uniform_tag_node d tag : _ tag_node =
  { tag_root = (if Option.is_some d.root then tag else None);
    tag_default_child = (if d.child_count = 0 then None else tag);
    tag_children = SegMap.empty;
    tag_child_count = 0 }
let uniform_node d tag : _ node = d, uniform_tag_node d tag

(* invariants: the input is already valid *)
let drop_tag_default_child (d, t) =
  if t.tag_default_child = None then (d, t) else
    let tag_children =
      SegMap.merge
        (fun _ child tag_child ->
           match child, tag_child with
           | None, _ -> assert false
           | Some d, None -> Some (uniform_tag_node d t.tag_default_child)
           | Some _, Some t -> Some t)
        d.children t.tag_children
    in
    d, { t with tag_default_child = None; tag_children; tag_child_count = d.child_count }

(* The caller must establish the node invariants above, including accurate
   child counts and a default tag exactly when a child inherits it. *)
let mk_tree d t : _ t =
  if Option.is_none d.root && d.child_count = 0 then empty else non_empty (d, t)

let[@inline] root_node (data, tag) =
  {root = Some data; children = SegMap.empty; child_count = 0},
  {tag_root = Some tag; tag_default_child = None; tag_children = SegMap.empty; tag_child_count = 0}

let[@inline] root_opt v = Option.map root_node v

let[@inline] root v = non_empty @@ root_node v

let[@inline] prefix_node path n : _ node =
  let f seg (d, t) =
    {root = None; children = SegMap.singleton seg d; child_count = 1},
    {tag_root = None; tag_default_child = None; tag_children = SegMap.singleton seg t; tag_child_count = 1}
  in
  List.fold_right f path n

let[@inline] prefix path = Option.map @@ prefix_node path

let[@inline] singleton (path, (d, t)) = prefix path (root (d, t))

(** {1 Equality} *)

let get_children_node (d, t) =
  SegMap.merge
    (fun _ d' t' ->
       match d', t' with
       | None, _ -> assert false
       | Some d, None -> Some (d, uniform_tag_node d t.tag_default_child)
       | Some d, Some t -> Some (d, t))
    d.children t.tag_children
let get_children_node2 (d, t1, t2) =
  SegMap.merge
    (fun _ d_t1 t2' ->
       match d_t1, t2' with
       | None, _ -> assert false
       | Some (d, t1), None -> Some (d, t1, uniform_tag_node d t2.tag_default_child)
       | Some (d, t1), Some t2 -> Some (d, t1, t2))
    (get_children_node (d, t1)) t2.tag_children
let split_children combined = SegMap.map fst combined, SegMap.map snd combined
let split_option = function None -> None, None | Some (d, t) -> Some d, Some t

let rec equal_tag_node eq_tag (d, t1, t2) =
  t1 == t2 ||
  Option.equal eq_tag t1.tag_root t2.tag_root &&
  equal_tag_children eq_tag (d, t1, t2)

and equal_tag_children eq_tag (d, t1, t2) =
  (Option.equal eq_tag t1.tag_default_child t2.tag_default_child &&
   SegMap.is_empty t1.tag_children && SegMap.is_empty t2.tag_children) ||
  SegMap.for_all (fun _ -> equal_tag_node eq_tag) (get_children_node2 (d, t1, t2))

let rec equal_data_node eq n1 n2 =
  n1 == n2 ||
  Option.equal eq n1.root n2.root &&
  SegMap.equal (equal_data_node eq) n1.children n2.children

let equal_node eq_data eq_tag (d1, t1) (d2, t2) =
  (d1 == d2 || equal_data_node eq_data d1 d2) &&
  (t1 == t2 || equal_tag_node eq_tag (d1, t1, t2))

let equal eq_data eq_tag = Option.equal (equal_node eq_data eq_tag)

(** {1 Getting data} *)

let child_node d default = function
  | Some t -> (d, t)
  | None -> uniform_node d default

let find_child_node seg (d, t) : _ node option =
  Option.map (fun child ->
      child_node child t.tag_default_child (SegMap.find_opt seg t.tag_children))
    (SegMap.find_opt seg d.children)

let rec find_node_cont path n k =
  match path with
  | [] -> k n
  | seg::path ->
    Option.bind (find_child_node seg n) @@ fun n ->
    find_node_cont path n k

let find_subtree path v =
  Option.bind v @@ fun n -> find_node_cont path n non_empty

let find_root_node (d, t) =
  match d.root with
  | None -> None
  | Some r -> Some (r, Option.get t.tag_root)

let find_singleton path v =
  Option.bind v @@ fun n -> find_node_cont path n find_root_node

let find_root v = Option.bind v find_root_node

(** {1 Updating} *)

let updated_count count old_child new_child =
  match old_child, new_child with
  | None, Some _ -> count + 1
  | Some _, None -> count - 1
  | _ -> count

let rec update_node_cont path (d, t) (k : (_, 'tag) t -> (_, 'tag) t) =
  match path with
  | [] -> k @@ non_empty (d, t)
  | seg::path ->
    let old_child = SegMap.find_opt seg d.children in
    let old_tag_child =
      match old_child with None -> None | Some _ -> SegMap.find_opt seg t.tag_children
    in
    let child, tag_child =
      split_option @@
      match old_child with
      | None -> prefix path @@ k empty
      | Some d -> update_node_cont path (child_node d t.tag_default_child old_tag_child) k
    in
    let children = SegMap.update seg (fun _ -> child) d.children
    and tag_children = SegMap.update seg (fun _ -> tag_child) t.tag_children
    in
    let child_count = updated_count d.child_count old_child child
    and tag_child_count = updated_count t.tag_child_count old_tag_child tag_child in
    let tag_default_child = if child_count = tag_child_count then None else t.tag_default_child in
    mk_tree {d with children; child_count} {t with tag_children; tag_child_count; tag_default_child}

let update_cont path v k =
  match v with
  | None -> prefix path @@ k empty
  | Some n -> update_node_cont path n k

let update_subtree path f v = update_cont path v f

let update_root f =
  function
  | None -> root_opt @@ f None
  | Some (d, t) ->
    let root, tag_root = split_option @@ f (find_root_node (d, t)) in
    mk_tree {d with root} {t with tag_root}

let update_singleton path f v = update_cont path v (update_root f)

(** {1 Union} *)

let union_option m r1 r2 =
  match r1, r2 with
  | None, None -> None
  | Some r, None | None, Some r -> Some r
  | Some r1, Some r2 -> Some (m r1 r2)

(* this function is optimized for the cases where the merging is rare *)
let rec union_node ~prefix m n1 n2 =
  let (nd1, nt1) as n1 = drop_tag_default_child n1
  and (nd2, nt2) as n2 = drop_tag_default_child n2
  in
  let root, tag_root = split_option @@
    union_option (m prefix) (find_root_node n1) (find_root_node n2)
  in
  let tag_exclusive_children =
    SegMap.union
      (fun _seg _t1 _t2 -> None)
      nt1.tag_children nt2.tag_children
  in
  let tag_overlapping_children = ref SegMap.empty in
  let child_count = ref (nd1.child_count + nd2.child_count) in
  let children =
    SegMap.union
      (fun seg d1 d2 ->
         decr child_count;
         let t1 = SegMap.find seg nt1.tag_children
         and t2 = SegMap.find seg nt2.tag_children
         in
         let d, t = union_node ~prefix:(prefix <: seg) m (d1, t1) (d2, t2) in
         tag_overlapping_children := SegMap.add seg t !tag_overlapping_children;
         Some d)
      nd1.children nd2.children
  in
  let tag_children = SegMap.union (fun _ _ _ -> assert false) tag_exclusive_children !tag_overlapping_children in
  {root; children; child_count = !child_count},
  {tag_root; tag_default_child = None; tag_children; tag_child_count = !child_count}

let union_ ~prefix m = union_option (union_node ~prefix m)

let[@inline] union ?(prefix=Emp) m = union_ ~prefix m

let union_subtree ?(prefix=Emp) m v1 (path, v2) =
  update_cont path v1 @@ fun v1 -> union_ ~prefix:(prefix <@ path) m v1 v2

let union_root ?(prefix=Emp) m v1 v2 =
  match v1 with
  | None -> root v2
  | Some (d1, t1) ->
    let root, tag_root = split_option @@
      union_option (m prefix) (find_root_node (d1, t1)) (Some v2)
    in
    non_empty ({d1 with root}, {t1 with tag_root})

let union_singleton ?(prefix=Emp) m v1 (path, v2) =
  update_cont path v1 @@ fun v1 -> union_root ~prefix:(prefix <@ path) m v1 v2

(** {1 Detaching subtrees} *)

let apply_and_update_cont path t (k : _ t -> 'ans * _ t) : 'ans * _ t =
  match t with
  | None -> let ans, t = k empty in ans, prefix path t
  | Some n ->
    let ans = ref None in
    let t = update_node_cont path n (fun t -> let a, t = k t in ans := Some a; t) in
    Option.get !ans, t

let detach_subtree path t = apply_and_update_cont path t @@ fun t -> t, empty

let detach_root =
  function
  | None -> None, empty
  | Some (d, t) ->
    find_root_node (d, t),
    mk_tree {d with root = None} {t with tag_root = None}

let detach_singleton path t = apply_and_update_cont path t detach_root

(** {1 Iteration} *)

let rec iter_node ~prefix f n =
  Option.iter (f prefix) (find_root_node n);
  SegMap.iter (fun seg -> iter_node ~prefix:(prefix <: seg) f) (get_children_node n)
let iter ?(prefix=Emp) f v = Option.iter (iter_node ~prefix f) v

let rec filter_map_node ~prefix f n : _ t =
  let root, tag_root = split_option @@ Option.bind (find_root_node n) (f prefix) in
  let child_count = ref 0 in
  let filter_child seg n =
    let child = filter_map_node ~prefix:(prefix <: seg) f n in
    if Option.is_some child then incr child_count;
    child
  in
  let children, tag_children = split_children @@ SegMap.filter_map filter_child (get_children_node n) in
  mk_tree {root; children; child_count = !child_count}
    {tag_root; tag_default_child = None; tag_children; tag_child_count = !child_count}
let filter_map ?(prefix=Emp) f v = Option.bind v @@ filter_map_node ~prefix f

let map ?prefix f = filter_map ?prefix @@ fun prefix (d, t) -> Some (f prefix (d, t))

let filter ?prefix f = filter_map ?prefix @@
  fun prefix (d, t) -> if f prefix (d, t) then Some (d, t) else None

(** {1 Conversion from/to Seq} *)

let to_seq_with_bwd_paths (type data) (type tag) ?prefix (t : (data, tag) t) =
  let module S = Algaeff.Sequencer.Make (struct type t = bwd_path * (data * tag) end) in
  S.run @@ fun () -> iter ?prefix (fun p (d, t) -> S.yield (p, (d, t))) t

let to_seq_values t = Seq.map snd @@
  to_seq_with_bwd_paths t

let to_seq ?prefix t = Seq.map (fun (p, v) -> Bwd.to_list p, v) @@
  to_seq_with_bwd_paths ?prefix t

let of_seq_with_merger ?prefix m = Seq.fold_left (union_singleton ?prefix m) empty

let of_seq s = of_seq_with_merger ~prefix:Emp (fun _ _ y -> y) s

(** {1 Tags} *)

type 'data untagged = ('data, unit) t

let rec map_tag_node f n =
  { tag_root = Option.map f n.tag_root
  ; tag_default_child = Option.map f n.tag_default_child
  ; tag_children = SegMap.map (map_tag_node f) n.tag_children
  ; tag_child_count = n.tag_child_count
  }

let[@inline] map_tag f : _ t -> _ t =
  function
  | None -> None
  | Some (d, t) -> Some (d, map_tag_node f t)

let[@inline] retag t : _ t -> _ t =
  function
  | None -> None
  | Some (d, _) -> non_empty @@ uniform_node d (Some t)

let[@inline] untag t = retag () t

let retag_subtree path t (v : _ t) : _ t = update_subtree path (retag t) v

let rec iter_tag_node (f : 'a -> unit) (t : 'a tag_node) =
  Option.iter f t.tag_root;
  Option.iter f t.tag_default_child;
  SegMap.iter (fun _ -> iter_tag_node f) t.tag_children

let set_of_tags (type tag) (cmp : tag -> tag -> int) (v : ('data, tag) t) : tag Seq.t =
  let module TagSet = Set.Make (struct type t = tag let compare = cmp end) in
  let set = ref TagSet.empty in
  Option.iter (fun (_, n) -> iter_tag_node (fun t -> set := TagSet.add t !set) n) v;
  TagSet.to_seq !set
