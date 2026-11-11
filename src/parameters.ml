type t = {
  min_decls : int;
  max_decls : int;
  max_depth : int;
  max_int : int;
  max_real : float;
  min_ident : int;
  max_ident : int;
  min_locals : int;
  max_locals : int;
  min_inputs : int;
  max_inputs : int;
  min_outputs : int;
  max_outputs : int;
  max_tuple_arity : int;
  max_exclusion_arity : int;
  max_clock_depth : int;
}

let default : t = {
  min_decls = 50 ;
  max_decls = 100 ;
  max_depth = 20 ;
  max_int = 2550 ;
  max_real = 2550.0 ;
  min_ident = 5 ;
  max_ident = 20 ;
  min_locals = 5 ;
  max_locals = 20 ;
  min_inputs = 1 ;
  max_inputs = 5 ;
  min_outputs = 1 ;
  max_outputs = 3 ;
  max_tuple_arity = 3 ;
  max_exclusion_arity = 5 ;
  max_clock_depth = 3 ;
}
