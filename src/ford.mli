open Graph

(* creates a flow graph : the initial capacities are copied and the initial flows are 0*)
val init_flow_graph: int graph -> int graph

val flow_max: 'a graph -> id list -> 'a -> 'a

(*takes a list of nodes (path) from the tgt to the src,
  finds the flow max and updates the flow graph*)
val update_flow_graph: int graph -> id list -> int graph

(*find_path gr src sink finds a path in gr from src to sink and returns it
  in the form of a list of nodes from the sink to the src*)
val find_path: int graph -> id -> id -> id list option

(*constructs a flow graph with maximum flow using the ford-fulkerson algorithm*)
val ford_fulkerson : int graph -> id -> id -> int graph