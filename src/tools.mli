open Graph

val clone_nodes: 'a graph -> 'b graph
val gmap: 'a graph -> ('a -> 'b) -> 'b graph
val add_arc: int graph -> id -> id -> int -> int graph
val init_flow_graph: int graph -> int graph
val update_flow_graph: int graph -> id list -> int graph
val find_path: int graph -> id -> id -> id list option
val ford_fulkerson : int graph -> id -> id -> int graph