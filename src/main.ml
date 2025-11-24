open Format

let usage = "usage: "^Sys.argv.(0)^" [options] file.lus main"
let verbose = ref false

let spec =
  [
    "-max-depth", Arg.Set_int Generator.max_depth, "Maximum equation depth";
    "-max-int", Arg.Set_int Generator.max_int, "Maximum int value";
    "-min-locals", Arg.Set_int Generator.min_locals, "Minimum number of local variables";
    "-max-locals", Arg.Set_int Generator.max_locals, "Maximum number of local variables";
    "-min-inputs", Arg.Set_int Generator.min_inputs, "Minimum number of input variables";
    "-max-inputs", Arg.Set_int Generator.max_inputs, "Maximum number of input variables";
    "-min-outputs", Arg.Set_int Generator.min_outputs, "Minimum number of output variables";
    "-max-outputs", Arg.Set_int Generator.max_outputs, "Maximum number of output variables";
    "-verbose", Arg.Set verbose, "print intermediate transformations";
    "-v", Arg.Set verbose, "print intermediate transformations";
  ]

let file, _main =
  let file = ref None in
  let main = ref None in
  let set_file s =
    if not (Filename.check_suffix s ".lus") then
      raise (Arg.Bad "no .lus extension");
    file := Some s
  in
  let set_main s =
    main := Some s
  in
  let cpt = ref 0 in
  let set s =
    incr cpt;
    match !cpt with
    | 1 -> set_file s
    | 2 -> set_main s
    | _ -> raise (Arg.Bad "Too many arguments")
  in
  Arg.parse spec set usage;
  (match !file with Some f -> f | None -> Arg.usage spec usage; exit 1),
  !main

(* let report_loc (b,e) = *)
(*   let l = b.pos_lnum in *)
(*   let fc = b.pos_cnum - b.pos_bol + 1 in *)
(*   let lc = e.pos_cnum - b.pos_bol + 1 in *)
(*   eprintf "File \"%s\", line %d, characters %d-%d:\n" file l fc lc *)

let () =
  let _ = open_out file in
  try
    Rnd.init ();
    let ast = Generator.choose_file 1 5 in
    Typed_ast_printer.print_node_list_std ast;
    exit 0
  with
    | e ->
        eprintf "Anomaly: %s\n@." (Printexc.to_string e);
        exit 1
