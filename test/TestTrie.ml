open Bwd
open Yuujinchou
module LT = ListAsTrie
module Q = QCheck2

let cmp_path = List.compare String.compare
let cmp (p1, _) (p2, _) = cmp_path p1 p2

let rawlist_to_list l = ListAsTrie.of_seq @@ List.to_seq l
let list_to_rawlist l = List.of_seq @@ ListAsTrie.to_seq l

let print_path = Q.Print.(list string)
let print_bwd_path = Q.Print.contramap Bwd.to_list print_path
let print_tagged = Q.Print.(pair int int)
let print_list = Q.Print.(contramap list_to_rawlist (list @@ pair print_path print_tagged))

let gen_path = Q.Gen.(list_small @@ string_small_of char_printable)
let gen_bwd_path = Q.Gen.map Bwd.of_list gen_path
let gen_tagged = Q.Gen.(pair int nat_small)
let gen_list = Q.Gen.map (fun l -> rawlist_to_list @@ List.sort_uniq cmp l)
    Q.Gen.(list_small @@ pair gen_path gen_tagged)

let obs_path = Q.Observable.(list string)
let obs_bwd_path = Q.Observable.contramap Bwd.to_list obs_path
let obs_tagged = Q.Observable.(pair int int)
let obs_list = Q.Observable.(contramap list_to_rawlist @@ list @@ pair obs_path (pair int int))

let of_list l = Trie.of_seq @@ ListAsTrie.to_seq l
let to_list t = ListAsTrie.of_seq @@ Trie.to_seq t

(* for iter *)
let bag_create () = ref []
let bag_push x l = l := x :: !l
let bag_eq l1 l2 = List.stable_sort compare l1 = List.stable_sort compare l2

let count = 100

let test_empty =
  Q.Test.make ~count ~name:"empty" Q.Gen.unit ~print:Q.Print.unit
    (fun () -> to_list Trie.empty = ListAsTrie.empty)
let test_is_empty =
  Q.Test.make ~count ~name:"is_empty" gen_list ~print:print_list
    (fun l -> Trie.is_empty (of_list l) = ListAsTrie.is_empty l)
let test_root =
  Q.Test.make ~count ~name:"root" gen_tagged ~print:print_tagged
    (fun x -> to_list (Trie.root x) = ListAsTrie.root x)
let test_root_opt =
  Q.Test.make ~count ~name:"root_opt" Q.Gen.(option gen_tagged) ~print:Q.Print.(option print_tagged)
    (fun x -> to_list (Trie.root_opt x) = ListAsTrie.root_opt x)
let test_prefix =
  Q.Test.make ~count ~name:"prefix" Q.Gen.(pair gen_path gen_list) ~print:Q.Print.(pair print_path print_list)
    (fun (p, l) -> to_list (Trie.prefix p (of_list l)) = ListAsTrie.prefix p l)
let test_singleton =
  Q.Test.make ~count ~name:"singleton" Q.Gen.(pair gen_path gen_tagged)
    ~print:Q.Print.(pair print_path print_tagged)
    (fun (p, x) -> to_list (Trie.singleton (p, x)) = ListAsTrie.singleton (p, x))

(* Trie.equal is not tested *)

let test_find_subtree =
  Q.Test.make ~count ~name:"find_subtree" Q.Gen.(pair gen_path gen_list) ~print:Q.Print.(pair print_path print_list)
    (fun (p, l) -> to_list (Trie.find_subtree p (of_list l)) = ListAsTrie.find_subtree p l)
let test_find_singleton =
  Q.Test.make ~count ~name:"find_singleton" Q.Gen.(pair gen_path gen_list) ~print:Q.Print.(pair print_path print_list)
    (fun (p, l) -> Trie.find_singleton p (of_list l) = ListAsTrie.find_singleton p l)
let test_find_root =
  Q.Test.make ~count ~name:"find_root" gen_list ~print:print_list
    (fun l -> Trie.find_root (of_list l) = ListAsTrie.find_root l)

let test_iter =
  Q.Test.make ~count ~name:"iter" Q.Gen.(pair (option gen_bwd_path) gen_list)
    ~print:Q.Print.(pair (option print_bwd_path) print_list)
    (fun (prefix, l) ->
       let calls1 = bag_create () in
       let calls2 = bag_create () in
       Trie.iter ?prefix (fun path x -> bag_push (path, x) calls1) (of_list l);
       ListAsTrie.iter ?prefix (fun path x -> bag_push (path, x) calls2) l;
       bag_eq !calls1 !calls2)
let test_map =
  Q.Test.make ~count ~name:"map"
    Q.Gen.(triple (option gen_bwd_path) (Q.fun2 obs_bwd_path obs_tagged gen_tagged) gen_list)
    ~print:Q.Print.(triple (option print_bwd_path) Q.Fn.print print_list)
    (fun (prefix, Fun (_, f), l) ->
       to_list (Trie.map ?prefix f (of_list l))
       =
       ListAsTrie.map ?prefix f l)
let test_filter =
  Q.Test.make ~count ~name:"filter"
    Q.Gen.(triple (option gen_bwd_path) (Q.fun2 obs_bwd_path obs_tagged bool) gen_list)
    ~print:Q.Print.(triple (option print_bwd_path) Q.Fn.print print_list)
    (fun (prefix, Fun (_, f), l) ->
       to_list (Trie.filter ?prefix f (of_list l))
       =
       ListAsTrie.filter ?prefix f l)
let test_filter_map =
  Q.Test.make ~count ~name:"filter_map"
    Q.Gen.(triple (option gen_bwd_path) (Q.fun2 obs_bwd_path Q.Observable.(pair int int) (option gen_tagged)) gen_list)
    ~print:Q.Print.(triple (option print_bwd_path) Q.Fn.print print_list)
    (fun (prefix, Fun (_, f), l) ->
       to_list
         (Trie.filter_map ?prefix f (of_list l))
       =
       ListAsTrie.filter_map ?prefix f l)

let test_update_subtree =
  Q.Test.make ~count ~name:"update_subtree"
    Q.Gen.(triple gen_path (Q.fun1 obs_list gen_list) gen_list)
    ~print:Q.Print.(triple print_path Q.Fn.print print_list)
    (fun (p, Fun (_, f), l) ->
       to_list
         (Trie.update_subtree p
            (fun t -> of_list (f (to_list t)))
            (of_list l))
       =
       ListAsTrie.update_subtree p f l)
let test_update_singleton =
  Q.Test.make ~count ~name:"update_singleton"
    Q.Gen.(triple gen_path (Q.fun1 Q.Observable.(option (pair int int)) (option gen_tagged)) gen_list)
    ~print:Q.Print.(triple print_path Q.Fn.print print_list)
    (fun (p, Fun (_, f), l) ->
       to_list
         (Trie.update_singleton p f (of_list l))
       =
       ListAsTrie.update_singleton p f l)
let test_update_root =
  Q.Test.make ~count ~name:"update_root"
    Q.Gen.(pair (Q.fun1 Q.Observable.(option (pair int int)) (option gen_tagged)) gen_list)
    ~print:Q.Print.(pair Q.Fn.print print_list)
    (fun (Fun (_, f), l) ->
       to_list
         (Trie.update_root f (of_list l))
       =
       ListAsTrie.update_root f l)

let gen_merge = Q.fun3 obs_bwd_path obs_tagged obs_tagged gen_tagged

let test_union =
  Q.Test.make ~count ~name:"union"
    Q.Gen.(quad (option gen_bwd_path) gen_merge gen_list gen_list)
    ~print:Q.Print.(quad (option print_bwd_path) Q.Fn.print print_list print_list)
    (fun (prefix, Fun (_, f), l1, l2) ->
       to_list
         (Trie.union ?prefix f (of_list l1) (of_list l2))
       =
       ListAsTrie.union ?prefix f l1 l2)
let test_union_subtree =
  Q.Test.make ~count ~name:"union_subtree"
    Q.Gen.(quad (option gen_bwd_path) gen_merge gen_list (pair gen_path gen_list))
    ~print:Q.Print.(quad (option print_bwd_path) Q.Fn.print print_list (pair print_path print_list))
    (fun (prefix, Fun (_, f), l1, (pre, l2)) ->
       to_list
         (Trie.union_subtree ?prefix f (of_list l1) (pre, of_list l2))
       =
       ListAsTrie.union_subtree ?prefix f l1 (pre, l2))
let test_union_singleton =
  Q.Test.make ~count ~name:"union_singleton"
    Q.Gen.(quad (option gen_bwd_path) gen_merge gen_list (pair gen_path gen_tagged))
    ~print:Q.Print.(quad (option print_bwd_path) Q.Fn.print print_list (pair print_path print_tagged))
    (fun (prefix, Fun (_, f), l1, b) ->
       to_list
         (Trie.union_singleton ?prefix f (of_list l1) b)
       =
       ListAsTrie.union_singleton ?prefix f l1 b)
let test_union_root =
  Q.Test.make ~count ~name:"union_root"
    Q.Gen.(quad (option gen_bwd_path) gen_merge gen_list gen_tagged)
    ~print:Q.Print.(quad (option print_bwd_path) Q.Fn.print print_list print_tagged)
    (fun (prefix, Fun (_, f), l1, x) ->
       to_list
         (Trie.union_root ?prefix f (of_list l1) x)
       =
       ListAsTrie.union_root ?prefix f l1 x)

let test_detach_subtree =
  Q.Test.make ~count ~name:"detach_subtree" Q.Gen.(pair gen_path gen_list)
    ~print:Q.Print.(pair print_path print_list)
    (fun (p, l) ->
       (fun (t1, t2) -> to_list t1, to_list t2)
         (Trie.detach_subtree p (of_list l))
       =
       ListAsTrie.detach_subtree p l)
let test_detach_singleton =
  Q.Test.make ~count ~name:"detach_singleton" Q.Gen.(pair gen_path gen_list)
    ~print:Q.Print.(pair print_path print_list)
    (fun (p, l) ->
       (fun (x, t) -> x, to_list t)
         (Trie.detach_singleton p (of_list l))
       =
       ListAsTrie.detach_singleton p l)
let test_detach_root =
  Q.Test.make ~count ~name:"detach_root" gen_list ~print:print_list
    (fun l ->
       (fun (x, t) -> x, to_list t)
         (Trie.detach_root (of_list l))
       =
       ListAsTrie.detach_root l)

let test_to_seq =
  Q.Test.make ~count ~name:"to_seq" Q.Gen.(pair (option gen_bwd_path) gen_list)
    ~print:Q.Print.(pair (option print_bwd_path) print_list)
    (fun (prefix, l) ->
       List.of_seq (Trie.to_seq ?prefix (of_list l))
       =
       List.of_seq (ListAsTrie.to_seq ?prefix l))
let test_to_seq_with_bwd_paths =
  Q.Test.make ~count ~name:"to_seq_with_bwd_paths" Q.Gen.(pair (option gen_bwd_path) gen_list)
    ~print:Q.Print.(pair (option print_bwd_path) print_list)
    (fun (prefix, l) ->
       List.of_seq (Trie.to_seq_with_bwd_paths ?prefix (of_list l))
       =
       List.of_seq (ListAsTrie.to_seq_with_bwd_paths ?prefix l))
let test_to_seq_values =
  Q.Test.make ~count ~name:"to_seq_values" gen_list ~print:print_list
    (fun l ->
       List.of_seq (Trie.to_seq_values (of_list l))
       =
       List.of_seq (ListAsTrie.to_seq_values l))
let test_of_seq =
  Q.Test.make ~count ~name:"of_seq"
    Q.Gen.(list_small @@ pair gen_path gen_tagged)
    ~print:Q.Print.(list @@ pair print_path print_tagged)
    (fun l ->
       to_list (Trie.of_seq (List.to_seq l))
       =
       ListAsTrie.of_seq (List.to_seq l))
let test_of_seq_with_merger =
  Q.Test.make ~count ~name:"of_seq_with_merger"
    Q.Gen.(triple (option gen_bwd_path) gen_merge (list_small @@ pair gen_path gen_tagged))
    ~print:Q.Print.(triple (option print_bwd_path) Q.Fn.print (list @@ pair print_path print_tagged))
    (fun (prefix, Fun (_, f), l) ->
       to_list (Trie.of_seq_with_merger ?prefix f (List.to_seq l))
       =
       ListAsTrie.of_seq_with_merger ?prefix f (List.to_seq l))
let test_map_tag =
  Q.Test.make ~count ~name:"map_tag"
    Q.Gen.(pair (Q.fun1 Q.Observable.int int) gen_list)
    ~print:Q.Print.(pair Q.Fn.print print_list)
    (fun (Fun (_, f), l) -> to_list (Trie.map_tag f (of_list l)) = ListAsTrie.map_tag f l)
let test_retag =
  Q.Test.make ~count ~name:"retag" Q.Gen.(pair int gen_list) ~print:Q.Print.(pair int print_list)
    (fun (t, l) -> to_list (Trie.retag t (of_list l)) = ListAsTrie.retag t l)
let test_retag_subtree =
  Q.Test.make ~count ~name:"retag_subtree" Q.Gen.(triple gen_path int gen_list) ~print:Q.Print.(triple print_path int print_list)
    (fun (p, t, l) -> to_list (Trie.retag_subtree p t (of_list l)) = ListAsTrie.retag_subtree p t l)
let test_untag =
  Q.Test.make ~count ~name:"untag" gen_list ~print:print_list
    (fun l -> to_list (Trie.untag (of_list l)) = ListAsTrie.untag l)
let test_set_of_tags =
  Q.Test.make ~count ~name:"set_of_tags" gen_list ~print:print_list
    (fun l -> bag_eq (List.of_seq (Trie.set_of_tags Int.compare (of_list l)))
         (List.of_seq (ListAsTrie.set_of_tags Int.compare l)))

let test_last_inheriting_child =
  Q.Test.make ~count:1 ~name:"last inheriting child" Q.Gen.unit
    (fun () ->
       let replace _ _ newer = newer in
       let put name tag t = Trie.union_singleton replace t ([name], ((), tag)) in
       let check t expected =
         List.of_seq (Trie.to_seq t) = List.map (fun (name, tag) -> [name], ((), tag)) expected &&
         bag_eq (List.of_seq (Trie.set_of_tags Int.compare t)) (List.sort_uniq Int.compare (List.map snd expected))
       in
       let a = put "a" 0 Trie.empty in
       let ab = Trie.union replace a (put "b" 0 a) in
       let filtered = Trie.filter (fun _ (_, tag) -> tag = 0) (put "drop" 1 ab) in
       List.for_all (fun base ->
           let inherited = Trie.retag 1 base in
           let added = put "c" 2 inherited in
           let mixed = put "a" 3 added in
           let replaced = put "b" 4 mixed in
           let detached, remaining = Trie.detach_subtree ["b"] mixed in
           check inherited ["a", 1; "b", 1] &&
           check added ["a", 1; "b", 1; "c", 2] &&
           check mixed ["a", 3; "b", 1; "c", 2] &&
           check replaced ["a", 3; "b", 4; "c", 2] &&
           check remaining ["a", 3; "c", 2] &&
           Trie.find_root detached = Some ((), 1))
         [ab; filtered])

let () =
  exit @@
  QCheck_base_runner.run_tests ~colors:true ~verbose:true ~long:true
    [ test_empty
    ; test_is_empty
    ; test_root
    ; test_root_opt
    ; test_prefix
    ; test_singleton
    ; test_find_subtree
    ; test_find_singleton
    ; test_find_root
    ; test_iter
    ; test_map
    ; test_filter
    ; test_filter_map
    ; test_update_subtree
    ; test_update_singleton
    ; test_update_root
    ; test_union
    ; test_union_subtree
    ; test_union_singleton
    ; test_union_root
    ; test_detach_subtree
    ; test_detach_singleton
    ; test_detach_root
    ; test_to_seq
    ; test_to_seq_with_bwd_paths
    ; test_to_seq_values
    ; test_of_seq
    ; test_of_seq_with_merger
    ; test_map_tag
    ; test_retag
    ; test_retag_subtree
    ; test_untag
    ; test_set_of_tags
    ; test_last_inheriting_child
    ]
