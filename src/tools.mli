open Graph

(* prend un graph et renvoie le même graphe sans les arcs *)
val clone_nodes: 'a graph -> 'b graph

(* prend un graph et une fonction f, applique f à tous les arcs et renvoie le graph *)
val gmap: 'a graph -> ('a -> 'b) -> 'b graph

(* adds n to the value of the arc between id1 and id2. If the arc does not exist, it is created *)
val add_arc: int graph -> id -> id -> int -> int graph

val is_in : 'a -> 'a list -> bool

val print_list : int list -> unit

