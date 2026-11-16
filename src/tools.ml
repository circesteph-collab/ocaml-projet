open Graph

(* assert false is of type ∀α.α, so the type-checker is happy. *)
let clone_nodes gr = 
  let new_gr = empty_graph in 
  let f id = new_node new_gr id
  in
  n_iter gr f


let gmap _gr _f = assert false
(* Replace _gr and _f by gr and f when you start writing the real function. *)
let add_arc _g _id1 _id2 _n = assert false