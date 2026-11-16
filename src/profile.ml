type features = {
  fby : bool;
  pre : bool;
  init : bool;
  globals : bool;
  functions : bool;
  excludes : bool;
  implies : bool;
  modulo : bool;
  clocks : bool;
  casts : bool;
}

type syntax = {
  real_add : string;
  real_mul : string;
  real_sub : string;
  real_neg : string;
  real_div : string;
  real_lt : string;
  real_le : string;
  real_gt : string;
  real_ge : string;
  int_div : string;
  function_keyword : string;
  force_paren : string;
  clock_annot : string;
  clock_decl_positive : string;
  clock_decl_negative : string;
  clock_decl_parents : string;
  clock_merge_guards : string;
}

type t = {
  name : string;
  features : features;
  syntax : syntax;
}

exception Error of string

let sections = [
  "profile", ["name"];
  "features", [
    "fby"; "pre"; "init"; "globals"; "functions";
    "excludes"; "implies"; "modulo"; "clocks"; "casts";
  ];
  "syntax", [
    "real_div"; "real_mul"; "real_sub"; "real_add"; "real_neg";
    "real_lt"; "real_le"; "real_gt"; "real_ge";
    "int_div"; "function_keyword" ; "force_paren";
    "clock_annot"; "clock_decl_positive"; "clock_decl_negative";
    "clock_decl_parents"; "clock_merge_guards"
  ];
]

let default_features : features = {
  fby = false;
  pre = true;
  init = true;
  globals = true;
  functions = true;
  excludes = true;
  implies = true;
  clocks = true;
  modulo = true;
  casts = true;
}

let default_syntax : syntax = {
  real_add = "+";
  real_mul = "*";
  real_sub = "-";
  real_neg = "-";
  real_div = "/";
  real_lt = "<";
  real_le = "<=";
  real_gt = ">";
  real_ge = ">=";
  int_div = "div";
  function_keyword = "function";
  force_paren = "false";
  clock_annot = " :: .";
  clock_decl_positive = "on";
  clock_decl_negative = "onot";
  clock_decl_parents = "true";
  clock_merge_guards = "false";
}

let default ~name : t = {
 name ;
 features = default_features ;
 syntax = default_syntax ;
}

let load filename =
  let error fmt =
    Printf.ksprintf
      (fun msg -> raise (Error (filename ^ ": " ^ msg)))
      fmt
  in

  let entries = Hashtbl.create 20 in
  let section = ref "" in

  let parse_line lineno line =
    let line = String.trim line in
    let len = String.length line in

    if len = 0 || line.[0] = '#' || line.[0] = ';' then
      ()
    else if line.[0] = '[' then begin
      if len < 3 || line.[len - 1] <> ']' then
        error "line %d: invalid section" lineno;

      let name = String.sub line 1 (len - 2) in
      if not (List.mem_assoc name sections) then
        error "line %d: unknown section [%s]" lineno name;

      section := name
    end
    else begin
      match String.index_opt line '=' with
      | None ->
        error "line %d: expected key = value" lineno

      | Some pos ->
        if !section = "" then
          error "line %d: missing section" lineno;

        let key =
          String.sub line 0 pos |> String.trim
        in
        let value =
          String.sub line (pos + 1) (len - pos - 1)
          |> String.trim
        in

        let allowed = List.assoc !section sections in
        if not (List.mem key allowed) then
          error "line %d: unknown option [%s].%s"
            lineno !section key;

        let full_key = !section ^ "." ^ key in
        if Hashtbl.mem entries full_key then
          error "line %d: duplicate option [%s].%s"
            lineno !section key;

        Hashtbl.add entries full_key value
    end
  in

  (* Parse the configuration file. *)
  let ic =
    try open_in filename
    with Sys_error msg -> error "%s" msg
  in

  (try
     let lineno = ref 0 in
     while true do
       let line = input_line ic in
       incr lineno;
       parse_line !lineno line
     done
   with
   | End_of_file -> close_in ic
   | exn -> close_in_noerr ic; raise exn);

  (* Retrieve an optional configuration value. *)
  let find section key =
    Hashtbl.find_opt entries (section ^ "." ^ key)
  in

  (* Retrieve a required value. *)
  let get section key =
    match find section key with
    | Some value -> value
    | None -> error "missing option [%s].%s" section key
  in

  (* Read a Boolean, using its default when absent. *)
  let get_bool ~default key =
    match find "features" key with
    | None -> default
    | Some "true" -> true
    | Some "false" -> false
    | Some value ->
      error "invalid Boolean [features].%s = %S" key value
  in

  (* Read a quoted string, using its default when absent. *)
  let get_syntax ~default key =
    match find "syntax" key with
    | None -> default
    | Some value ->
      let len = String.length value in

      if len < 2 ||
         value.[0] <> '"' ||
         value.[len - 1] <> '"'
      then
        error "expected quoted string for [syntax].%s" key;

      let result = String.sub value 1 (len - 2) in

      if String.contains result '"' then
        error "invalid quoted string for [syntax].%s" key;

      result
  in

  let name = get "profile" "name" in
  if name = "" then
    error "profile name cannot be empty";

  {
    name;
    features = {
      modulo = get_bool ~default:true "modulo";
      fby = get_bool ~default:false "fby";
      pre = get_bool ~default:true "pre";
      init = get_bool ~default:true "init";
      globals = get_bool ~default:true "globals";
      functions = get_bool ~default:true "functions";
      excludes = get_bool ~default:true "excludes";
      implies = get_bool ~default:true "implies";
      clocks = get_bool ~default:true "clocks";
      casts = get_bool ~default:true "casts";
    };
    syntax = {
      real_lt = get_syntax ~default:"<" "real_lt";
      real_le = get_syntax ~default:"<=" "real_le";
      real_gt = get_syntax ~default:">" "real_gt";
      real_ge = get_syntax ~default:">=" "real_ge";
      real_neg = get_syntax ~default:"-" "real_neg";
      real_sub = get_syntax ~default:"-" "real_sub";
      real_mul = get_syntax ~default:"*" "real_mul";
      real_add = get_syntax ~default:"+" "real_add";
      real_div = get_syntax ~default:"/" "real_div";
      int_div = get_syntax ~default:"div" "int_div";
      function_keyword = get_syntax ~default:"function" "function_keyword";
      force_paren = get_syntax ~default:"false" "force_paren";
      clock_annot = get_syntax ~default:" :: ." "clock_annot";
      clock_decl_positive = get_syntax ~default:"on" "clock_decl_positive";
      clock_decl_negative = get_syntax ~default:"onot" "clock_decl_negative";
      clock_decl_parents = get_syntax ~default:"true" "clock_decl_parents";
      clock_merge_guards = get_syntax ~default:"false" "clock_merge_guards";
    };
  }

let merge_features (a : features) (b : features) : features = {
  modulo = a.modulo && b.modulo;
  fby = a.fby && b.fby;
  pre = a.pre && b.pre;
  init = a.init && b.init;
  globals = a.globals && b.globals;
  functions = a.functions && b.functions;
  excludes = a.excludes && b.excludes;
  implies = a.implies && b.implies;
  clocks = a.clocks && b.clocks;
  casts = a.casts && b.casts;
}
