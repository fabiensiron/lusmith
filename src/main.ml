open Format
open Parameters
open Profile

let usage = "usage: "^Sys.argv.(0)^" [options] [file.lus]"
let verbose = ref false
let profile_files = ref []

let feature_updates : (Profile.features -> Profile.features) list ref = ref []
let syntax_updates : (Profile.syntax -> Profile.syntax) list ref = ref []
let parameters_updates : (Parameters.t -> Parameters.t) list ref = ref []
let add updates f = updates := f :: !updates
let apply updates initial =
  List.fold_left
    (fun current update -> update current)
    initial
    (List.rev !updates)

let set_feature update =
  Arg.Bool
    (fun value ->
       add feature_updates (fun f -> update f value))

let set_syntax update =
  Arg.String
    (fun value ->
       add syntax_updates (fun s -> update s value))

let set_int update =
  Arg.Int
    (fun value ->
       add parameters_updates (fun g -> update g value))

let spec =
  [
    (* Profile files: -profile may be repeated *)
    "-profile", Arg.String (fun path -> profile_files := path :: !profile_files), "Add a target profile";

    (* numerical parameters *)
    "-min-decls", set_int (fun g v -> {g with min_decls = v}), "Minimum number of declarations";
    "-max-decls", set_int (fun g v -> {g with max_decls = v}), "Maximum number of declarations";
    "-max-depth", set_int (fun g v -> {g with max_depth = v}), "Maximum equation depth";
    "-max-int", set_int (fun g v -> {g with max_int = v}), "Maximum int value";
    "-min-locals", set_int (fun g v -> {g with min_locals = v}), "Minimum number of local variables";
    "-max-locals", set_int (fun g v -> {g with max_locals = v}), "Maximum number of local variables";
    "-min-inputs", set_int (fun g v -> {g with min_inputs = v}), "Minimum number of input variables";
    "-max-inputs", set_int (fun g v -> {g with max_inputs = v}), "Maximum number of input variables";
    "-min-outputs", set_int (fun g v -> {g with min_outputs = v}), "Minimum number of output variables";
    "-max-outputs", set_int (fun g v -> {g with max_outputs = v}), "Maximum number of output variables";

    (* profile parameters *)
    "-set-fby", set_feature (fun f b -> {f with fby = b}), "Enable fby operators";
    "-set-pre", set_feature (fun f b -> {f with pre = b}), "Enable pre operators";
    "-set-init", set_feature (fun f b -> {f with init = b}), "Enable init operators";
    "-set-globals", set_feature (fun f b -> {f with globals = b}), "Enable global declarations";
    "-set-functions", set_feature (fun f b -> {f with functions = b}), "Enable function declaration";
    "-set-excludes", set_feature (fun f b -> {f with excludes = b}), "Enable exclusion expression";
    "-set-implies", set_feature (fun f b -> {f with implies = b}), "Enable implies expression";
    "-set-clocks", set_feature (fun f b -> {f with clocks = b}), "Enable clock operators";
    "-set-casts", set_feature (fun f b -> {f with casts = b}), "Enable cast operators";

    (* syntax parameters *)
    "-set-real-div", set_syntax (fun s v -> {s with real_div = v}), "Set real division operator syntax";
    "-set-int-div", set_syntax (fun s v -> {s with int_div = v}), "Set integer division operator syntax";
    "-set-function-keyword", set_syntax (fun s v -> {s with function_keyword = v}),
      "Set function keyword syntax";

    (* misc *)
    "-verbose", Arg.Set verbose, "print intermediate transformations";
    "-v", Arg.Set verbose, "print intermediate transformations";
  ]

let output_file = ref None
let main_name = ref None

let positional =
  let count = ref 0 in
  fun value ->
    incr count;
    match !count with
    | 1 ->
      if not (Filename.check_suffix value ".lus") then
        raise (Arg.Bad "expected a .lus output filename");
      output_file := Some value
    | 2 ->
      main_name := Some value
    | _ ->
      raise (Arg.Bad "too many positional arguments")

let load_profiles () =
  match List.rev !profile_files with
  | [] -> [] (* TODO: default profile Profile.default ~name:"default" *)
  | paths -> List.map Profile.load paths

let merge_profiles (profiles : Profile.t list) =
  match profiles with
  | [] -> (Profile.default ~name:"default").features
  | first :: rest ->
    List.fold_left
      (fun features profile ->
         Profile.merge_features features profile.Profile.features)
      first.features
      rest

(* Generate one AST using the common semantic configuration. *)
let generate (profile : Profile.t) (parameters : Parameters.t) =
  let module G = Generator.Make (struct
      let profile = profile
      let parameters = parameters
    end) in

  G.choose_file parameters.min_decls parameters.max_decls

(* Print the same AST with a target-specific syntax configuration. *)
let print_ast syntax fmt ast =
  let module P = Typed_ast_printer.Make (struct
      let syntax = syntax
    end) in

  P.print_node_list fmt ast;
  pp_print_newline fmt ()

let write_file path syntax ast =
  let oc = open_out path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () ->
       let fmt = formatter_of_out_channel oc in
       print_ast syntax fmt ast;
       pp_print_flush fmt ())

(* Avoid using arbitrary profile names directly as path fragments. *)
let safe_filename_component s =
  String.map
    (function
      | 'a'..'z' | 'A'..'Z' | '0'..'9' | '_' | '-' as c -> c
      | _ -> '_')
    s

let run () =
  Arg.parse spec positional usage;

  let profiles = load_profiles () in

  (* 1. Intersect the semantic features. *)
  let features = merge_profiles profiles in

  (* 2. Apply CLI overrides to the intersection. *)
  let features = apply feature_updates features in

  (* 3. Resolve generation parameters. *)
  let parameters =
    apply parameters_updates Parameters.default
  in

  let common_profile = {
    (Profile.default ~name:"intersection") with features;
  } in

  (* 4. Generate exactly once. *)
  Rnd.init ();
  let ast = generate common_profile parameters in

  (* 5. Print for every target, retaining its own syntax. *)
  let syntax_of profile =
    apply syntax_updates profile.Profile.syntax
  in

  match profiles, !output_file with
  | [profile], None ->
      print_ast (syntax_of profile) std_formatter ast

  | [profile], Some path ->
      write_file path (syntax_of profile) ast

  | profiles, output ->
      let base =
        match output with
        | Some path -> path
        | None -> "generated.lus"
      in

      let stem = Filename.chop_extension base in

      List.iteri
        (fun index profile ->
           let name = safe_filename_component profile.Profile.name in
           let path =
             Printf.sprintf "%s.%02d-%s.lus"
               stem (index + 1) name
           in

           write_file path (syntax_of profile) ast;

           if !verbose then
             eprintf "Generated %s@." path)
        profiles;

  (* Main node selection remains TODO, as in your original main. *)
  ignore !main_name

(*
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
*)
let () =
  try run () with
  | Profile.Error msg
  | Sys_error msg
  | Invalid_argument msg ->
    eprintf "Error: %s@." msg;
    exit 1
  | e ->
    eprintf "Anomaly: %s@." (Printexc.to_string e);
    exit 1
(*  ignore file;
  try
    Rnd.init ();
    let ast = Generator.choose_file 10 20 in
    Typed_ast_printer.print_node_list_std ast;
    exit 0
  with
    | e ->
        eprintf "Anomaly: %s\n@." (Printexc.to_string e);
        exit 1 *)
