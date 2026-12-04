open Graph
open Tools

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
  let maxf = flow_max gr path Int.max_int in 
  let rec loop gr path maxf = match path with
    | [] -> gr
    | [_] -> gr
    | id1 :: id2 :: rest ->
      let gr2 = add_arc gr id1 id2 (- maxf) in
      let gr3 = add_arc gr2 id2 id1 maxf in 
      loop gr3 (id2 :: rest) maxf
  in loop gr path maxf
;;
let rec find_path_loop gr node snk acu =
  let arcs = out_arcs gr node in
  let rec loop gr node snk arcs = 
    match arcs with
    | [] -> None
    | a :: rest ->
      if a.lbl > 0 && not (is_in a.tgt acu) then
        begin if a.tgt = snk then (Some [snk]) else
            match (find_path_loop gr a.tgt snk (a.tgt::acu)) with
            | None -> loop gr node snk rest
            | Some path -> Some (a.tgt :: path)
        end
      else loop gr node snk rest
  in loop gr node snk arcs
;; 


(*find_path gr src sink finds a path in gr from src to sink and returns it
  in the form of a list of nodes from the sink to the src*)
let find_path gr src snk = find_path_loop gr src snk [src] ;;

let clean_graph gr base_gr =
  let new_gr = clone_nodes gr in 
  let f g arc = match find_arc base_gr arc.src arc.tgt with
    | None -> new_arc g {src=arc.tgt;tgt=arc.src;lbl=arc.lbl}
    | Some _ -> g
  in e_fold gr f new_gr
;;

(*constructs a flow graph with maximum flow using the ford-fulkerson algorithm*)
let ford_fulkerson gr src sink = 
  let flow_gr = init_flow_graph gr in 
  let rec fulkerson flow_gr src sink =
    begin
      match find_path flow_gr src sink with
      | None -> flow_gr
      | Some l ->
        let new_flow_gr = update_flow_graph flow_gr (src::l) in 
        fulkerson new_flow_gr src sink
    end
  in 
  let fulk = fulkerson flow_gr src sink in
  clean_graph fulk gr 
;;
