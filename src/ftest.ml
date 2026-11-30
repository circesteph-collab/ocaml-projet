open Mygraph
open Gfile
open Tools
let () =

  (* Check the number of command-line arguments *)
  if Array.length Sys.argv <> 5 then
    begin
      Printf.printf
        "\n ✻  Usage: %s infile source sink outfile\n\n%s%!" Sys.argv.(0)
        ("    🟄  infile  : input file containing a graph\n" ^
         "    🟄  source  : identifier of the source vertex (used by the ford-fulkerson algorithm)\n" ^
         "    🟄  sink    : identifier of the sink vertex (ditto)\n" ^
         "    🟄  outfile : output file in which the result should be written.\n\n") ;
      exit 0
    end ;


  (* Arguments are : infile(1) source-id(2) sink-id(3) outfile(4) *)

  let infile = Sys.argv.(1)
  and outfile = Sys.argv.(4)

  (* These command-line arguments are not used for the moment. *)
  and source = int_of_string Sys.argv.(2)
  and sink = int_of_string Sys.argv.(3)
  in

  (* Open file *)
  let str_graph = from_file infile in
  let graph = gmap str_graph int_of_string in

  let path = find_path graph source sink in
  match path with
  | None -> Printf.printf "None\n%!"
  | Some l -> let () = List.iter (Printf.printf "%d ") l ;

                let flow = ford_fulkerson graph source sink in 
                let str_flow = gmap flow string_of_int in

                (* Rewrite the graph that has been read. *)
                let () = write_file outfile str_flow in



                () in ()