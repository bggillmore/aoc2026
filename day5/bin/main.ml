let () = print_endline "Hello, World!"

let set (s : string) (i : int) (c : char) : string =
  let b = Bytes.of_string s in
  Bytes.set b i c;
  Bytes.unsafe_to_string b
;;

let replace (s : string) (a : char) (b : char) : string = 
  let rec loop s i =
    if i = String.length s then s
    else if s.[i] = a then loop (set s i b) (i+1)
    else loop s (i+1)
  in loop s 0
;; 


let bksp (s : string) : string =
  if String.length s > 1 then
    (String.sub s 0 ((String.length s)-1))
    (*(String.sub s 1 ((String.length s)-1))*)
  else
    "0"
;;

let int_of_op_str (s : string) : int = int_of_string (String.sub s 1 ((String.length s)-1))

let parse_op (op_str : string) (helper_func : (string -> string -> string)): (string -> string) =
  if String.contains op_str '>' then
    let a = op_str.[0] in
    let b = op_str.[3] in
    (fun x -> (helper_func (replace x a b) x))
  else
    match op_str.[0] with
    | '*' -> (fun x -> (helper_func (string_of_int ((int_of_string x) * (int_of_op_str op_str))) x))
    | '/' -> (fun x -> (helper_func (string_of_int ((int_of_string x) / (int_of_op_str op_str))) x))
    | 'o' -> (fun x -> (helper_func (Printf.sprintf "%o" (int_of_string x)) x))
    | 'b' -> (fun x -> (helper_func (bksp x) x))
    | _ -> (fun x -> (helper_func (string_of_int(int_of_string (x ^ op_str))) x))
;;

let anon_builder (tst : string list) (helper_func : (string -> string -> string)) : ((string -> string) array) =
  let res = (Array.make (List.length tst) (fun x->x)) in
  let rec loop i t = 
    match t with
    | [] -> ()
    | x::v -> res.(i) <- (parse_op x helper_func); loop (i+1) v
  in 
  loop 0 tst;
  res
;;

let exec_op (ops : (string -> string) array) (idx : int) (s : string) : string = ops.(idx) s

let tst_case = [
  "/2"; 
  "1->9";
  "bksp";
  "*9";
  "oct"; 
  "9";
]

let tst_case = [
  "*7";
  "bksp";
  "/2";
  "*8";
  "oct";
  "1->9";
  "0->2";
  "9"; 
  "4";
]

let run_tests ops =
  let op_len = Array.length ops in
  let tbl = Hashtbl.create (op_len*op_len*op_len) in
  for i = 0 to op_len-1 do
    let res1 = exec_op ops i "0" in
    Hashtbl.replace tbl res1 ();

    for j = 0 to op_len-1 do
      let res2 = exec_op ops j res1 in
      Hashtbl.replace tbl res2 ();

      for k = 0 to op_len-1 do 
        let res3 = exec_op ops k res2 in
        Hashtbl.replace tbl res3 ()
      done
    done
  done;
  tbl
;;

let op_executers = anon_builder tst_case (fun x y -> x)
let tbl = run_tests op_executers
let key_sum = Hashtbl.fold (fun key _v accum -> (int_of_string key) + accum) tbl 0
let () = Printf.printf "Part A: %d\n" key_sum

(* Part B *)

let pow (a : int) (b : int) : int =
  let rec loop res n =
    if n = 0 then 
      res
    else 
      loop (res * b) (n-1)
  in
  loop a (b-1)
;;

(*
let run_tests ops =
  let op_len = Array.length ops in
  let tbl = Hashtbl.create (pow op_len op_len) in
  for i = 0 to op_len-1 do
    let res = ref (exec_op ops i "0") in
    Hashtbl.replace tbl !res ();

    (* just random walk each op code? *)
    for _ = 0 to (pow (130*op_len) 8) do
      let n = if (String.length !res) = 4 then Random.int 7 else Random.int (op_len) in
      res := (exec_op ops n !res);
      Hashtbl.replace tbl !res ();
    done
  done;
  tbl
;;
*)

let rec run_helper ops op_len tbl res i d =
  if i <> d then
    (*let end_idx = if (String.length res) = 4 then op_len-2 else op_len-1 in *)
    let end_idx = op_len-1 in
    for j = 0 to end_idx do
      let rres = ref (exec_op ops j res) in
      if not (Hashtbl.mem tbl !rres) then begin
        Hashtbl.replace tbl !rres ();
        run_helper ops op_len tbl !rres (i+1) d
      end
      else ()
    done
  else ()
;;

let run_tests ops =
  let op_len = Array.length ops in
  let tbl = Hashtbl.create (pow op_len op_len) in
  for i = op_len-1 to op_len-1 do
    run_helper ops op_len tbl "0" 0 100000
  done;
  tbl
;;


let helper_func (a : string) (b : string) : string =
  if (String.length a) > 4 then
    b
  else
    a
;;

(* 24559409 is too low *)
(* 31537219 is too low *)

let op_executers = anon_builder tst_case helper_func
let tbl = run_tests op_executers
let key_sum = Hashtbl.fold (fun key _v accum -> (int_of_string key) + accum) tbl 0
let () = Printf.printf "Part A: %d\n" key_sum
