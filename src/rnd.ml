module R = Random
module State = R.State

module CharSet = struct
  type t = char array
  let choose t = t.(R.int @@ Array.length t)

  let init_generic () =
    let t = Array.make 95 '0' in
    (* create the character dataset *)
    let k = ref 0 in
    for i = 32 to 126 do
      t.(!k) <- Char.chr i; k := !k + 1
    done;
    t

  let init_id () =
    let t = Array.make 63 '0' in
    (* create the character dataset *)
    let k = ref 0 in
    for i = 65 to 90 do
      t.(!k) <- Char.chr i; k := !k + 1
    done;
    for i = 97 to 122 do
      t.(!k) <- Char.chr i; k := !k + 1
    done;
    for i = 48 to 57 do
      t.(!k) <- Char.chr i; k := !k + 1
    done;
    t.(!k) <- '_';
    t

  let init_id_nodigit () =
    let t = Array.make 53 '0' in
    (* create the character dataset *)
    let k = ref 0 in
    for i = 65 to 90 do
      t.(!k) <- Char.chr i; k := !k + 1
    done;
    for i = 97 to 122 do
      t.(!k) <- Char.chr i; k := !k + 1
    done;
    t.(!k) <- '_';
    t

  let init_id_nodigit_nocap () =
    let t = Array.make 27 '0' in
    (* create the character dataset *)
    let k = ref 0 in
    for i = 97 to 122 do
      t.(!k) <- Char.chr i; k := !k + 1
    done;
    t.(!k) <- '_';
    t

  let init_id_nodigit_nocap_nounderscore () =
    let t = Array.make 26 '0' in
    (* create the character dataset *)
    let k = ref 0 in
    for i = 97 to 122 do
      t.(!k) <- Char.chr i; k := !k + 1
    done;
    t

  let cset = ref @@ init_generic ()
  let id_cset = ref @@ init_id ()
  let id_nodigit_cset = ref @@ init_id_nodigit ()
  let id_nodigit_nocap_cset = ref @@ init_id_nodigit_nocap ()
  let id_nodigit_nocap_nounderscore_cset = ref @@ init_id_nodigit_nocap_nounderscore ()
end

let init ?seed () =
  match seed with
  | None -> R.self_init ()
  | Some seed -> R.init seed

let choose_bool = R.bool

let rec choose_string ~(cset_first: CharSet.t) ~(cset: CharSet.t) min max =
  let c = CharSet.choose cset_first in
  if min > max then failwith "min should be less than max";
  if max <= 0 then ""
  else if min < 1 && choose_bool () then ""
  else Char.escaped c ^ (choose_string ~cset_first:cset ~cset (min - 1) (max - 1))

let choose_int = R.full_int

let choose_real = R.float

let choose_list_elt l =
  List.nth l @@ choose_int @@ List.length l

(* FIXME: here, we really need a uniform distribution in [min; max]. *)
let rec choose_list f min max =
  if min > max then failwith "min should be less than max";
  if max <= 0 then []
  else if min < 1 && choose_bool () then []
  else f ()::(choose_list f (min - 1) (max - 1))
