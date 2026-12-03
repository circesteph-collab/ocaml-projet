open Graph

(* prend un graph et renvoie le même graphe sans les arcs *)
val clone_nodes: 'a graph -> 'b graph

(* prend un graph et une fonction f, applique f à tous les arcs et renvoie le graph *)
val gmap: 'a graph -> ('a -> 'b) -> 'b graph

(* adds n to the value of the arc between id1 and id2. If the arc does not exist, it is created *)
val add_arc: int graph -> id -> id -> int -> int graph

(* creates a flow graph : the initial capacities are copied and the initial flows are 0*)
val init_flow_graph: int graph -> int graph

(*takes a list of nodes (path) from the tgt to the src,
  finds the flow max and updates the flow graph*)
val update_flow_graph: int graph -> id list -> int graph

val is_in : 'a -> 'a list -> bool

val print_list : int list -> unit

(*find_path gr src sink finds a path in gr from src to sink and returns it
  in the form of a list of nodes from the sink to the src*)
val find_path: int graph -> id -> id -> id list option

(*constructs a flow graph with maximum flow using the ford-fulkerson algorithm*)
val ford_fulkerson : int graph -> id -> id -> int graph