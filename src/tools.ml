open Graph

(* prend un graph et renvoie le même graphe sans les arcs *)
let clone_nodes gr = 
  let new_gr = empty_graph in 
  n_fold gr new_node new_gr ;;

(* prend un graph et une fonction f, applique f à tous les arcs et renvoie le graph *)
let gmap gr f =
  let new_f g a = new_arc g ({src = a.src; tgt = a.tgt; lbl = f a.lbl}) in
  let new_gr = clone_nodes gr in 
  e_fold gr new_f new_gr ;;


(* adds n to the value of the arc between id1 and id2. If the arc does not exist, it is created *)
let add_arc g id1 id2 n = let arc = find_arc g id1 id2 in 
  match arc with 
  | Some a -> 
    let new_a = {src = a.src; tgt=a.tgt; lbl=a.lbl+n} in
    new_arc g new_a 
  | None -> let new_a = {src = id1; tgt=id2; lbl=n} in 
    new_arc g new_a ;;

(* creates a flow graph : the initial capacities are copied and the initial flows are 0*)
let init_flow_graph gr =
  let f g arc = new_arc g {src=arc.tgt; tgt=arc.src; lbl=0} in 
  e_fold gr f gr ;;

let rec flow_max gr path min  =
  match path with
  | [] -> min
  | id1 :: id2 :: rest -> begin
      match find_arc gr id1 id2 with
      | None -> failwith "Erreur"
      | Some a -> if a.lbl < min then flow_max gr (id2 :: rest) a.lbl 
        else flow_max gr (id2 ::rest) min
    end
  | [_] -> min
;;

(*takes a list of nodes (path) from the tgt to the src,
  finds the flow max and updates the flow graph*)
let update_flow_graph gr path = 
  let rev_path = List.rev path in
  let maxf = flow_max gr rev_path Int.max_int in 
  let rec loop gr path maxf = match path with
    | [] -> gr
    | [_] -> gr
    | id1 :: id2 :: rest ->
      let gr2 = add_arc gr id1 id2 (- maxf) in
      let gr3 = add_arc gr2 id2 id1 maxf in 
      loop gr3 (id2 :: rest) maxf
  in loop gr rev_path maxf
;;

(*
let find_next gr src node =
  let f gr src node current next   = 
    if next = src then None else
    match (find_arc gr node next) with
    | None -> current
    | Some a -> if a.lbl > 0 then Some next else current
  in
  n_fold gr (f gr src node) None
;;

(*
let find_next gr src node =
  let out_arcs = out_arcs gr src in 
  let rec check arc  *)

let rec find_path_loop gr src node snk l =
  if (src = snk) then l else
    let next = find_next gr src node in
    match next with
    | None -> None
    | Some x -> match l with
      | None -> find_path_loop gr src x snk (Some [x])
      | Some l2 -> find_path_loop gr src x snk (Some (x::l2))
;;*)

let rec is_in e l = match l with
| [] -> false
| x :: rest -> if x=e then true else is_in e rest 
;;

let print_list l =
  List.iter (Printf.printf "%d %!") l ;
  Printf.printf "\n%!" ;;

let rec find_path_loop gr node snk acu =
  let arcs = out_arcs gr node in 
  Printf.printf "search %d to %d \n%!" node snk ;
  let rec loop gr node snk arcs = 
    match arcs with
    | [] -> Printf.printf "no out_arcs\n%!" ; None
    | a :: rest ->
      if a.lbl > 0 && not (is_in a.tgt acu) then
        begin if a.tgt = snk then (Some (snk::acu)) else
          match (find_path_loop gr a.tgt snk (a.tgt::acu)) with
            | None -> loop gr node snk rest
            | Some _path -> Some (a.tgt :: acu)
        end
      else loop gr node snk rest
  in loop gr node snk arcs
;; 


(*find_path gr src sink finds a path in gr from src to sink and returns it
  in the form of a list of nodes from the sink to the src*)
let find_path gr src snk = find_path_loop gr src snk [src] ;;

let clean_graph gr base_gr =
  let new_gr = clone_nodes gr in 
  let f new_gr arc = match find_arc base_gr arc.src arc.tgt with
    | None -> new_gr
    | Some _ -> new_arc new_gr arc
  in e_fold gr f new_gr
;;

(*constructs a flow graph with maximum flow using the ford-fulkerson algorithm*)
let ford_fulkerson gr src sink = 
  let flow_gr = init_flow_graph gr in 
  let rec fulkerson flow_gr src sink = begin
    match find_path gr src sink with
    | None -> Printf.printf "None\n%!" ; flow_gr
    | Some l -> 
      List.iter (Printf.printf "%d %!") l ;
      let new_flow_gr = update_flow_graph flow_gr l in 
      fulkerson new_flow_gr src sink end
  in 
  let fulk = fulkerson flow_gr src sink in
  clean_graph fulk gr 
;;
