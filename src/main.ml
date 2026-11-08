open Format

let usage = "usage: "^Sys.argv.(0)^" [options] file.lus main"
let verbose = ref false

let spec =
  [
    (* numerical parameters *)
    "-max-depth", Arg.Set_int Generator.max_depth, "Maximum equation depth";
    "-max-int", Arg.Set_int Generator.max_int, "Maximum int value";
    "-min-locals", Arg.Set_int Generator.min_locals, "Minimum number of local variables";
    "-max-locals", Arg.Set_int Generator.max_locals, "Maximum number of local variables";
    "-min-inputs", Arg.Set_int Generator.min_inputs, "Minimum number of input variables";
    "-max-inputs", Arg.Set_int Generator.max_inputs, "Maximum number of input variables";
    "-min-outputs", Arg.Set_int Generator.min_outputs, "Minimum number of output variables";
    "-max-outputs", Arg.Set_int Generator.max_outputs, "Maximum number of output variables";

    (* profile parameters *)
    "-set-fby", Arg.Bool (fun b -> Generator.enable_fby := b), "Set fby operators";
    "-set-pre", Arg.Bool (fun b -> Generator.enable_pre := b), "Set pre operators";
    "-set-init", Arg.Bool (fun b -> Generator.enable_init := b), "Set init operators";
    "-set-globals", Arg.Bool (fun b -> Generator.enable_globals := b), "Set global declarations";
    "-set-functions", Arg.Bool (fun b -> Generator.enable_functions := b), "Set excludes declaration";
    "-set-excludes", Arg.Bool (fun b -> Generator.enable_excludes := b), "Set excludes expression";
    "-set-implies", Arg.Bool (fun b -> Generator.enable_implies := b), "Set implies expression";
    "-set-clocks", Arg.Bool (fun b -> Generator.enable_clocks := b), "Set clock operators";
    "-set-casts", Arg.Bool (fun b -> Generator.enable_casts := b), "Set cast operators";

    (* syntax parameters *)
    "-set-real-div", Arg.String (fun b -> Typed_ast_printer.op_real_div := b), "Set real div operator syntax";
    "-set-int-div", Arg.String (fun b -> Typed_ast_printer.op_int_div := b), "Set int div operator syntax";

    (* misc *)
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
  (!file, (* TODO *)
  (* (match !file with Some f -> f | None -> Arg.usage spec usage; exit 1), *)
   !main)

let () =
  ignore file;
  try
    Rnd.init ();
    let ast = Generator.choose_file 10 20 in
    Typed_ast_printer.print_node_list_std ast;
    exit 0
  with
    | e ->
        eprintf "Anomaly: %s\n@." (Printexc.to_string e);
        exit 1
