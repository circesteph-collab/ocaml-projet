open Mygraph
open Gfile
open Tools
open Graph
open Ford

 
let all_nodes gr = 
  let iter_to_list l id = id::l in 
  let unsorted = n_fold gr iter_to_list [] in 
  List.sort compare unsorted
;;

let all_arcs gr =
  let iter_to_list l id = id::l in 
  let unsorted = e_fold gr iter_to_list [] in 
  List.sort compare unsorted
;;

let same_nodes gr1 gr2 =
  let nodes1 = all_nodes gr1 in 
  let nodes2 = all_nodes gr2 in 
  nodes1 = nodes2
;;

let same_arcs gr1 gr2 =
  let arcs1 = all_arcs gr1 in 
  let arcs2 = all_arcs gr2 in 
  arcs1 = arcs2
;;

let same_graph gr1 gr2 =
  (same_arcs gr1 gr2) && (same_nodes gr1 gr2)
;;


let test_clone_nodes gr =
  (*test same nodes*)
  let nodes_only = clone_nodes gr in
  let test1 = same_nodes gr nodes_only in
  Printf.printf "test clone_nodes_1 : %B\n%!" test1 ;

  (*test same_arcs*)
  Printf.printf "test clone_nodes_2 : %B\n%!" (same_arcs gr gr) ;
  Printf.printf "test clone_nodes_3 : %B\n%!" (not (same_arcs gr nodes_only) ) ;

  (*test there is no arcs*)
  e_iter nodes_only (fun _a -> exit 1) ;
  Printf.printf "test clone_nodes_4 : true\n\n%!" ;
;;

let test_gmap str_gr =
  let int_gr = gmap str_gr int_of_string in 
  let str_gr_2 = gmap int_gr string_of_int in 
  Printf.printf "test gmap 1 : %B\n\n%!" (same_graph str_gr str_gr_2)
;;

let test_add_arc gr =
  let add_all_arcs num gr arc =
    add_arc gr arc.src arc.tgt num
  in
  let gr1 = e_fold gr (add_all_arcs 10) gr in
  let gr2 = e_fold gr1 (add_all_arcs (-10)) gr1 in 
  Printf.printf "test add_arc 1 : %B\n\n%!" (same_graph gr gr2)
;;

let test_init_flow_graph gr = 
  (*tests that every arc in gr has a matching arc in init_gr
  with src and tgt inverted and with lbl=0*)
  let init_gr = init_flow_graph gr in 
  let f_fold b arc = if not b then false else begin
    match (find_arc init_gr arc.tgt arc.src) with
    | None -> false
    | Some arc2 -> (arc2.lbl = 0)
  end in
  let test1 = e_fold gr f_fold true in 
  Printf.printf "test init_flow_graph 1 : %B\n\n%!" test1
;;

let compare_find_path num_test gr src snk expected =
  let check = match find_path gr src snk with
    | None -> expected = None
    | Some x -> begin match expected with
      | None -> false
      | Some l -> is_in x l
    end
  in
  Printf.printf "test find_path %d : %B\n%!" num_test check
;;

let test_find_path graph1 =
  compare_find_path 1 graph1 0 5 (Some [[2;4;5]]) ;
  compare_find_path 2 graph1 3 4 (Some [[4]]) ;
  compare_find_path 3 graph1 4 4 (None);
  compare_find_path 4 graph1 1 2 (None);
  Printf.printf "\n%!" 
;;


let () = 
let str_graph = from_file "graph1.txt" in
test_clone_nodes str_graph ;
test_gmap str_graph ;
let int_graph = gmap str_graph int_of_string in 
test_add_arc int_graph ;
test_init_flow_graph int_graph ;
test_find_path int_graph ;

()