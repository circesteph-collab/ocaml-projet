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

let rec is_in e l = match l with
  | [] -> false
  | x :: rest -> if x=e then true else is_in e rest 
;;

let print_list l =
  List.iter (Printf.printf "%d %!") l ;
  Printf.printf "\n%!" ;;
