open Graph

(* prend un graph et renvoie le même graphe sans les arcs *)
let clone_nodes gr = 
  let new_gr = empty_graph in 
  n_fold gr new_node new_gr ;;

(* prend un graph et une fonction f, applique f à tous les arcs et renvoie le graph *)
let gmap gr f = let fiter a  =  f a ; () in 
  e_iter gr fiter ; gr ;;

(* adds n to the value of the arc between id1 and id2. If the arc does not exist, it is created *)
let add_arc g id1 id2 n = let arc = find_arc g id1 id2 in 
  match arc with 
  | Some a -> e_fold a ( fun a =  a.lbl += n)
  | None -> add_arc  