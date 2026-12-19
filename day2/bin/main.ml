(*
let map_char c =
  match c with
  | 'r' -> 1
  | 'o' -> 2
  | 'y' -> 3
  | 'g' -> 4
  | 'b' -> 5
  | 'v' -> 6
  | _ -> -1
;;

let rec encode_tst_case s =
  match s with
  | [] -> []
  | a::b -> map_char(a)::encode_tst_case(b)

let get_distance a b =
  if a = b then
    6
  else if a < b then
    b-a
  else 
    6-a+b
;;

*)
let map_char c =
  match c with
  | 'r' -> 6
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> -1
;;

let map_int i =
  match i with
  | 6 -> 1
  | 1 -> 2
  | 2 -> 3
  | 3 -> 4
  | 4 -> 5
  | 5 -> 6
  | _ -> -1
;;

let rec encode_tst_case s =
  match s with
  | [] -> []
  | a::b -> map_char(a)::encode_tst_case(b)

let get_distance aa bb =
  let a = map_int aa in
  let b = map_int bb in
  if a = b then
    6
  else if a < b then
    b-a
  else 
    6-a+b
;;

let rec perform_walk a l =
  match l with
  | [] -> 0
  | i::v -> get_distance a i + perform_walk i v
;;

let rec perform_walk_sorted a l =
  perform_walk a (List.sort (fun a b -> compare b a) l)
;;

let tst_case = ['r'; 'o'; 'y'; 'g'; 'b'; 'v']
let tst_ints = encode_tst_case tst_case 
let res = perform_walk 6 tst_ints
let () = Printf.printf "Part A: Test 1: %d\n" res

let tst_case = ['o'; 'b'; 'b'; 'v'; 'b']
let tst_ints = encode_tst_case tst_case 
let res = perform_walk 6 tst_ints
let () = Printf.printf "Part A: Test 2: %d\n" res

let tst_case = ['v'; 'b'; 'g'; 'y'; 'o'; 'r']
let tst_ints = encode_tst_case tst_case 
let res = perform_walk 6 tst_ints
let () = Printf.printf "Part A: Test 3: %d\n" res

let tst_case = ['v'; 'v'; 'v'; 'v'; 'v'; 'v']
let tst_ints = encode_tst_case tst_case 
let res = perform_walk 6 tst_ints
let () = Printf.printf "Part A: Test 4: %d\n" res

let tst_case = ['b'; 'o'; 'r'; 'g'; 'v'; 'b'; 'r'; 'g'; 'o'; 'r'; 'g'; 'v'; 'g'; 'v'; 'o'; 'v'; 'o'; 'r'; 'b'; 'b'; 'b'; 'r'; 'v'; 'b'; 'v'; 'b'; 'o'; 'o'; 'o'; 'g'; 'o'; 'o'; 'o'; 'g'; 'r'; 'o'; 'r'; 'g'; 'b'; 'b'; 'r'; 'r'; 'b'; 'g'; 'r'; 'r'; 'g'; 'r'; 'v'; 'o'; 'g'; 'o'; 'b'; 'g'; 'r'; 'g'; 'g'; 'o'; 'g'; 'b'; 'v'; 'v'; 'o'; 'b'; 'r'; 'r'; 'g'; 'r'; 'o'; 'r'; 'b'; 'r'; 'v'; 'r'; 'r'; 'b'; 'o'; 'g'; 'v'; 'r'; 'v'; 'g'; 'b'; 'r'; 'o'; 'v'; 'b'; 'v'; 'o'; 'b'; 'o'; 'g'; 'b'; 'r'; 'g'; 'b'; 'r'; 'v'; 'r'; 'r'; 'g'; 'o'; 'g'; 'g'; 'v'; 'r'; 'b'; 'g'; 'v'; 'r'; 'v'; 'b'; 'r'; 'r'; 'b'; 'o'; 'g'; 'o'; 'r'; 'g'; 'g'; 'v'; 'o'; 'g'; 'v'; 'g'; 'r'; 'g'; 'r'; 'r'; 'b'; 'g'; 'b'; 'g'; 'g'; 'r'; 'g'; 'v'; 'g'; 'v'; 'b'; 'g'; 'o'; 'g'; 'g'; 'r'; 'g'; 'g'; 'r'; 'g'; 'o'; 'g'; 'o'; 'g'; 'o'; 'v'; 'o'; 'g'; 'r'; 'o'; 'b'; 'g'; 'v'; 'g'; 'g'; 'r'; 'g'; 'r'; 'r'; 'v'; 'o'; 'r'; 'o'; 'r'; 'b'; 'o'; 'g'; 'g'; 'b'; 'g'; 'b'; 'r'; 'r'; 'g'; 'r'; 'b'; 'b'; 'b'; 'r'; 'r'; 'o'; 'v'; 'v'; 'b'; 'g'; 'g'; 'o'; 'o'; 'r'; 'o'; 'g'; 'v'; 'o'; 'g'; 'v'; 'o'; 'r'; 'v'; 'b'; 'o'; 'v'; 'o'; 'r'; 'r'; 'b'; 'g'; 'v'; 'o'; 'o'; 'o'; 'b'; 'g'; 'r'; 'g'; 'b'; 'v'; 'g'; 'g'; 'v'; 'v'; 'g'; 'o'; 'b'; 'g'; 'v'; 'g'; 'r'; 'g'; 'v'; 'g'; 'r'; 'r'; 'r'; 'r'; 'o'; 'g'; 'o'; 'v'; 'b'; 'r'; 'g'; 'v'; 'g'; 'b'; 'g'; 'g'; 'o'; 'v'; 'b'; 'g'; 'r'; 'b'; 'o'; 'g'; 'o'; 'b'; 'v'; 'v'; 'b'; 'v'; 'g'; 'g'; 'o'; 'b'; 'o'; 'b'; 'r'; 'r'; 'g'; 'o'; 'o'; 'r'; 'v'; 'g'; 'b'; 'b'; 'o'; 'v'; 'o'; 'r'; 'r'; 'v'; 'g'; 'g'; 'g'; 'o'; 'g'; 'b'; 'g'; 'r'; 'r'; 'o'; 'b'; 'r'; 'b'; 'b'; 'o'; 'g'; 'g'; 'b'; 'g'; 'r'; 'v'; 'v'; 'o'; 'b'; 'g'; 'v'; 'r'; 'b'; 'r'; 'r'; 'v'; 'b'; 'b'; 'g'; 'g'; 'o'; 'g'; 'v'; 'o'; 'g'; 'g'; 'g'; 'v'; 'r'; 'o'; 'o'; 'o'; 'g'; 'b'; 'b'; 'o'; 'o'; 'o'; 'g'; 'b'; 'b'; 'b'; 'r'; 'g'; 'b'; 'g'; 'v'; 'b'; 'g'; 'r'; 'g'; 'g'; 'g'; 'v'; 'g'; 'r'; 'g'; 'g'; 'o'; 'g'; 'r'; 'r'; 'g'; 'g'; 'r'; 'o'; 'r'; 'r'; 'v'; 'o'; 'o'; 'b'; 'b'; 'o'; 'g'; 'g'; 'o'; 'g'; 'v'; 'b'; 'r'; 'b'; 'r'; 'r'; 'g'; 'r'; 'r'; 'g'; 'v'; 'g'; 'g'; 'g'; 'b'; 'r'; 'g'; 'r'; 'o'; 'b'; 'v'; 'o'; 'b'; 'v'; 'g'; 'b'; 'r'; 'o'; 'o'; 'b'; 'b'; 'v'; 'r'; 'r'; 'o'; 'g'; 'r'; 'o'; 'g'; 'g'; 'o'; 'v'; 'v'; 'o'; 'g'; 'r'; 'v'; 'g'; 'v'; 'g'; 'b'; 'o'; 'g'; 'g'; 'g'; 'g'; 'v'; 'b'; 'g'; 'v'; 'v'; 'v'; 'o'; 'g'; 'o'; 'b'; 'o'; 'r'; 'g'; 'g'; 'r'; 'v'; 'v'; 'o'; 'r'; 'b'; 'o'; 'v'; 'r'; 'r'; 'g'; 'g'; 'g'; 'o'; 'g'; 'g'; 'g'; 'v'; 'r'; 'o'; 'o'; 'v'; 'o'; 'o'; 'b'; 'v'; 'o'; 'b'; 'b'; 'r'; 'b'; 'r'; 'b'; 'v'; 'r'; 'o'; 'v'; 'v'; 'v'; 'g'; 'v'; 'g'; 'g'; 'g'; 'o'; 'r'; 'r'; 'o'; 'b'; 'g'; 'r'; 'g'; 'r'; 'b'; 'g'; 'v'; 'o'; 'v'; 'o'; 'g'; 'b'; 'g'; 'o'; 'g'; 'o'; 'g'; 'g'; 'g'; 'b'; 'b'; 'r'; 'r'; 'b'; 'r'; 'r'; 'v'; 'g'; 'b'; 'b'; 'r'; 'g'; 'b'; 'b'; 'b'; 'g'; 'r'; 'g'; 'v'; 'o'; 'o'; 'v'; 'o'; 'b'; 'o'; 'v'; 'g'; 'g'; 'g'; 'g'; 'r'; 'r'; 'g'; 'b'; 'b'; 'b'; 'v'; 'g'; 'r'; 'r'; 'b'; 'g'; 'o'; 'r'; 'v'; 'o'; 'b'; 'o'; 'o'; 'b'; 'v'; 'r'; 'o'; 'g'; 'g'; 'r'; 'g'; 'g'; 'o'; 'r'; 'o'; 'v'; 'r'; 'r'; 'o'; 'r'; 'g'; 'v'; 'b'; 'v'; 'g'; 'v'; 'g'; 'g'; 'v'; 'g'; 'o'; 'o'; 'o'; 'g'; 'g'; 'g'; 'o'; 'r'; 'v'; 'b'; 'o'; 'g'; 'b'; 'g'; 'r'; 'o'; 'g'; 'g'; 'o'; 'v'; 'g'; 'o'; 'g'; 'r'; 'o'; 'r'; 'v'; 'v'; 'v'; 'g'; 'r'; 'g'; 'b'; 'v'; 'b'; 'o'; 'g'; 'r'; 'r'; 'g'; 'b'; 'r'; 'g'; 'v'; 'o'; 'o'; 'b'; 'g'; 'g'; 'r'; 'g'; 'b'; 'b'; 'g'; 'o'; 'g'; 'g'; 'b'; 'b'; 'g'; 'r'; 'g'; 'o'; 'g'; 'r'; 'b'; 'o'; 'o'; 'r'; 'g'; 'g'; 'g'; 'g'; 'b'; 'v'; 'g'; 'o'; 'v'; 'r'; 'v'; 'o'; 'o'; 'b'; 'v'; 'b'; 'g'; 'g'; 'g'; 'v'; 'o'; 'g'; 'b'; 'o'; 'r'; 'v'; 'g'; 'v'; 'r'; 'g'; 'o'; 'o'; 'o'; 'b'; 'o'; 'o'; 'o'; 'v'; 'g'; 'g'; 'g'; 'r'; 'o'; 'o'; 'g'; 'r'; 'g'; 'g'; 'o'; 'v'; 'r'; 'g'; 'b'; 'g'; 'o'; 'o'; 'r'; 'g'; 'v'; 'o'; 'v'; 'g'; 'r'; 'o'; 'o'; 'b'; 'g'; 'b'; 'g'; 'o'; 'v'; 'g'; 'b'; 'g'; 'r'; 'v'; 'v'; 'g'; 'r'; 'b'; 'b'; 'b'; 'o'; 'o'; 'o'; 'g'; 'o'; 'r'; 'v'; 'r'; 'r'; 'r'; 'v'; 'o'; 'r'; 'b'; 'r'; 'o'; 'o'; 'v'; 'o'; 'b'; 'o'; 'b'; 'o'; 'g'; 'v'; 'o'; 'o'; 'r'; 'g'; 'r'; 'r'; 'r'; 'r'; 'o'; 'r'; 'r'; 'g'; 'r'; 'g'; 'g'; 'o'; 'r'; 'o'; 'v'; 'g'; 'v'; 'o'; 'b'; 'r'; 'r'; 'r'; 'r'; 'o'; 'o'; 'o'; 'r'; 'o'; 'b'; 'o'; 'b'; 'g'; 'r'; 'r'; 'v'; 'g'; 'g'; 'g'; 'o'; 'b'; 'v'; 'b'; 'g'; 'r'; 'v'; 'b'; 'b'; 'r'; 'o'; 'o'; 'b'; 'v'; 'o'; 'o'; 'r'; 'o'; 'o'; 'b'; 'g'; 'g'; 'b'; 'o'; 'o'; 'o'; 'b'; 'r'; 'b'; 'o'; 'b'; 'o'; 'g'; 'b'; 'b'; 'b'; 'g'; 'g'; 'b'; 'v'; 'r'; 'r'; 'o'; 'g'; 'b'; 'g'; 'v'; 'b'; 'g'; 'v'; 'r'; 'o'; 'r'; 'b'; 'o'; 'r'; 'g'; 'r'; 'v'; 'v'; 'v'; 'b'; 'r'; 'o'; 'o'; 'o'; 'g'; 'o'; 'v'; 'r'; 'g'; 'b'; 'r'; 'g'; 'g'; 'r'; 'r'; 'o'; 'r'; 'b'; 'o'; 'o'; 'b'; 'b'; 'r'; 'b'; 'g'; 'r'; 'b'; 'g'; 'r'; 'g'; 'b'; 'g'; 'o'; 'r'; 'r'; 'g'; 'b'; 'v'; 'o'; 'b'; 'v'; 'o'; 'b'; 'o'; 'r'; 'b'; 'b'; 'g'; 'r'; 'g'; 'v'; 'o'; 'r'; 'b'; 'v'; 'g'; 'v'; 'g'; 'g'; 'r'; 'b'; 'b'; 'o'; 'b'; 'r'; 'g'; 'g'; 'o'; 'r'; 'b'; 'r'; 'v'; 'g'; 'g'; 'r'; 'o'; 'g'; 'v'; 'r'; 'g'; 'b'; 'g'; 'o'; 'o'; 'b'; 'v'; 'b'; 'g'; 'o'; 'v'; 'v'; 'o'; 'g'; 'g'; 'g'; 'g'; 'b'; 'v'; 'b'; 'r'; 'b'; 'v'; 'b'; 'g'; 'b'; 'o'; 'b'; 'v'; 'o'; 'r'; 'v'; 'b'; 'g'; 'g'; 'b']
let tst_ints = encode_tst_case tst_case 
let res = perform_walk 6 tst_ints
let () = Printf.printf "Part A: Test 5: %d\n" res

(* Part B *)

let tst_case = ['r'; 'y'; 'b'; 'r'; 'y'; 'b'; ]
let tst_ints = encode_tst_case tst_case 
let res = perform_walk_sorted 6 tst_ints
let () = Printf.printf "Part B: Test 1: %d == %d\n" res 32

let tst_case = ['v'; 'r'; 'v'; 'b'; 'v'; 'g'; ]
let tst_ints = encode_tst_case tst_case 
let res = perform_walk_sorted 6 tst_ints
let () = Printf.printf "Part B: Test 2: %d == %d\n" res 33

let tst_case = ['g'; 'r'; 'o'; 'o'; 'v'; 'y'; 'y'; 'o'; 'y'; 'o'; ]
let tst_ints = encode_tst_case tst_case 
let res = perform_walk_sorted 6 tst_ints
let () = Printf.printf "Part B: Test 3: %d == %d\n" res 55

let tst_case = ['r'; 'o'; 'y'; 'g'; 'b'; 'v'; 'r'; 'o'; 'y'; 'g'; 'b'; 'v'; 'r'; 'o'; 'y'; 'g'; 'b'; 'v'; ]
let tst_ints = encode_tst_case tst_case 
let res = perform_walk_sorted 6 tst_ints
let () = Printf.printf "Part B: Test 4: %d == %d\n" res 103

let tst_case = ['b'; 'o'; 'r'; 'g'; 'v'; 'b'; 'r'; 'g'; 'o'; 'r'; 'g'; 'v'; 'g'; 'v'; 'o'; 'v'; 'o'; 'r'; 'b'; 'b'; 'b'; 'r'; 'v'; 'b'; 'v'; 'b'; 'o'; 'o'; 'o'; 'g'; 'o'; 'o'; 'o'; 'g'; 'r'; 'o'; 'r'; 'g'; 'b'; 'b'; 'r'; 'r'; 'b'; 'g'; 'r'; 'r'; 'g'; 'r'; 'v'; 'o'; 'g'; 'o'; 'b'; 'g'; 'r'; 'g'; 'g'; 'o'; 'g'; 'b'; 'v'; 'v'; 'o'; 'b'; 'r'; 'r'; 'g'; 'r'; 'o'; 'r'; 'b'; 'r'; 'v'; 'r'; 'r'; 'b'; 'o'; 'g'; 'v'; 'r'; 'v'; 'g'; 'b'; 'r'; 'o'; 'v'; 'b'; 'v'; 'o'; 'b'; 'o'; 'g'; 'b'; 'r'; 'g'; 'b'; 'r'; 'v'; 'r'; 'r'; 'g'; 'o'; 'g'; 'g'; 'v'; 'r'; 'b'; 'g'; 'v'; 'r'; 'v'; 'b'; 'r'; 'r'; 'b'; 'o'; 'g'; 'o'; 'r'; 'g'; 'g'; 'v'; 'o'; 'g'; 'v'; 'g'; 'r'; 'g'; 'r'; 'r'; 'b'; 'g'; 'b'; 'g'; 'g'; 'r'; 'g'; 'v'; 'g'; 'v'; 'b'; 'g'; 'o'; 'g'; 'g'; 'r'; 'g'; 'g'; 'r'; 'g'; 'o'; 'g'; 'o'; 'g'; 'o'; 'v'; 'o'; 'g'; 'r'; 'o'; 'b'; 'g'; 'v'; 'g'; 'g'; 'r'; 'g'; 'r'; 'r'; 'v'; 'o'; 'r'; 'o'; 'r'; 'b'; 'o'; 'g'; 'g'; 'b'; 'g'; 'b'; 'r'; 'r'; 'g'; 'r'; 'b'; 'b'; 'b'; 'r'; 'r'; 'o'; 'v'; 'v'; 'b'; 'g'; 'g'; 'o'; 'o'; 'r'; 'o'; 'g'; 'v'; 'o'; 'g'; 'v'; 'o'; 'r'; 'v'; 'b'; 'o'; 'v'; 'o'; 'r'; 'r'; 'b'; 'g'; 'v'; 'o'; 'o'; 'o'; 'b'; 'g'; 'r'; 'g'; 'b'; 'v'; 'g'; 'g'; 'v'; 'v'; 'g'; 'o'; 'b'; 'g'; 'v'; 'g'; 'r'; 'g'; 'v'; 'g'; 'r'; 'r'; 'r'; 'r'; 'o'; 'g'; 'o'; 'v'; 'b'; 'r'; 'g'; 'v'; 'g'; 'b'; 'g'; 'g'; 'o'; 'v'; 'b'; 'g'; 'r'; 'b'; 'o'; 'g'; 'o'; 'b'; 'v'; 'v'; 'b'; 'v'; 'g'; 'g'; 'o'; 'b'; 'o'; 'b'; 'r'; 'r'; 'g'; 'o'; 'o'; 'r'; 'v'; 'g'; 'b'; 'b'; 'o'; 'v'; 'o'; 'r'; 'r'; 'v'; 'g'; 'g'; 'g'; 'o'; 'g'; 'b'; 'g'; 'r'; 'r'; 'o'; 'b'; 'r'; 'b'; 'b'; 'o'; 'g'; 'g'; 'b'; 'g'; 'r'; 'v'; 'v'; 'o'; 'b'; 'g'; 'v'; 'r'; 'b'; 'r'; 'r'; 'v'; 'b'; 'b'; 'g'; 'g'; 'o'; 'g'; 'v'; 'o'; 'g'; 'g'; 'g'; 'v'; 'r'; 'o'; 'o'; 'o'; 'g'; 'b'; 'b'; 'o'; 'o'; 'o'; 'g'; 'b'; 'b'; 'b'; 'r'; 'g'; 'b'; 'g'; 'v'; 'b'; 'g'; 'r'; 'g'; 'g'; 'g'; 'v'; 'g'; 'r'; 'g'; 'g'; 'o'; 'g'; 'r'; 'r'; 'g'; 'g'; 'r'; 'o'; 'r'; 'r'; 'v'; 'o'; 'o'; 'b'; 'b'; 'o'; 'g'; 'g'; 'o'; 'g'; 'v'; 'b'; 'r'; 'b'; 'r'; 'r'; 'g'; 'r'; 'r'; 'g'; 'v'; 'g'; 'g'; 'g'; 'b'; 'r'; 'g'; 'r'; 'o'; 'b'; 'v'; 'o'; 'b'; 'v'; 'g'; 'b'; 'r'; 'o'; 'o'; 'b'; 'b'; 'v'; 'r'; 'r'; 'o'; 'g'; 'r'; 'o'; 'g'; 'g'; 'o'; 'v'; 'v'; 'o'; 'g'; 'r'; 'v'; 'g'; 'v'; 'g'; 'b'; 'o'; 'g'; 'g'; 'g'; 'g'; 'v'; 'b'; 'g'; 'v'; 'v'; 'v'; 'o'; 'g'; 'o'; 'b'; 'o'; 'r'; 'g'; 'g'; 'r'; 'v'; 'v'; 'o'; 'r'; 'b'; 'o'; 'v'; 'r'; 'r'; 'g'; 'g'; 'g'; 'o'; 'g'; 'g'; 'g'; 'v'; 'r'; 'o'; 'o'; 'v'; 'o'; 'o'; 'b'; 'v'; 'o'; 'b'; 'b'; 'r'; 'b'; 'r'; 'b'; 'v'; 'r'; 'o'; 'v'; 'v'; 'v'; 'g'; 'v'; 'g'; 'g'; 'g'; 'o'; 'r'; 'r'; 'o'; 'b'; 'g'; 'r'; 'g'; 'r'; 'b'; 'g'; 'v'; 'o'; 'v'; 'o'; 'g'; 'b'; 'g'; 'o'; 'g'; 'o'; 'g'; 'g'; 'g'; 'b'; 'b'; 'r'; 'r'; 'b'; 'r'; 'r'; 'v'; 'g'; 'b'; 'b'; 'r'; 'g'; 'b'; 'b'; 'b'; 'g'; 'r'; 'g'; 'v'; 'o'; 'o'; 'v'; 'o'; 'b'; 'o'; 'v'; 'g'; 'g'; 'g'; 'g'; 'r'; 'r'; 'g'; 'b'; 'b'; 'b'; 'v'; 'g'; 'r'; 'r'; 'b'; 'g'; 'o'; 'r'; 'v'; 'o'; 'b'; 'o'; 'o'; 'b'; 'v'; 'r'; 'o'; 'g'; 'g'; 'r'; 'g'; 'g'; 'o'; 'r'; 'o'; 'v'; 'r'; 'r'; 'o'; 'r'; 'g'; 'v'; 'b'; 'v'; 'g'; 'v'; 'g'; 'g'; 'v'; 'g'; 'o'; 'o'; 'o'; 'g'; 'g'; 'g'; 'o'; 'r'; 'v'; 'b'; 'o'; 'g'; 'b'; 'g'; 'r'; 'o'; 'g'; 'g'; 'o'; 'v'; 'g'; 'o'; 'g'; 'r'; 'o'; 'r'; 'v'; 'v'; 'v'; 'g'; 'r'; 'g'; 'b'; 'v'; 'b'; 'o'; 'g'; 'r'; 'r'; 'g'; 'b'; 'r'; 'g'; 'v'; 'o'; 'o'; 'b'; 'g'; 'g'; 'r'; 'g'; 'b'; 'b'; 'g'; 'o'; 'g'; 'g'; 'b'; 'b'; 'g'; 'r'; 'g'; 'o'; 'g'; 'r'; 'b'; 'o'; 'o'; 'r'; 'g'; 'g'; 'g'; 'g'; 'b'; 'v'; 'g'; 'o'; 'v'; 'r'; 'v'; 'o'; 'o'; 'b'; 'v'; 'b'; 'g'; 'g'; 'g'; 'v'; 'o'; 'g'; 'b'; 'o'; 'r'; 'v'; 'g'; 'v'; 'r'; 'g'; 'o'; 'o'; 'o'; 'b'; 'o'; 'o'; 'o'; 'v'; 'g'; 'g'; 'g'; 'r'; 'o'; 'o'; 'g'; 'r'; 'g'; 'g'; 'o'; 'v'; 'r'; 'g'; 'b'; 'g'; 'o'; 'o'; 'r'; 'g'; 'v'; 'o'; 'v'; 'g'; 'r'; 'o'; 'o'; 'b'; 'g'; 'b'; 'g'; 'o'; 'v'; 'g'; 'b'; 'g'; 'r'; 'v'; 'v'; 'g'; 'r'; 'b'; 'b'; 'b'; 'o'; 'o'; 'o'; 'g'; 'o'; 'r'; 'v'; 'r'; 'r'; 'r'; 'v'; 'o'; 'r'; 'b'; 'r'; 'o'; 'o'; 'v'; 'o'; 'b'; 'o'; 'b'; 'o'; 'g'; 'v'; 'o'; 'o'; 'r'; 'g'; 'r'; 'r'; 'r'; 'r'; 'o'; 'r'; 'r'; 'g'; 'r'; 'g'; 'g'; 'o'; 'r'; 'o'; 'v'; 'g'; 'v'; 'o'; 'b'; 'r'; 'r'; 'r'; 'r'; 'o'; 'o'; 'o'; 'r'; 'o'; 'b'; 'o'; 'b'; 'g'; 'r'; 'r'; 'v'; 'g'; 'g'; 'g'; 'o'; 'b'; 'v'; 'b'; 'g'; 'r'; 'v'; 'b'; 'b'; 'r'; 'o'; 'o'; 'b'; 'v'; 'o'; 'o'; 'r'; 'o'; 'o'; 'b'; 'g'; 'g'; 'b'; 'o'; 'o'; 'o'; 'b'; 'r'; 'b'; 'o'; 'b'; 'o'; 'g'; 'b'; 'b'; 'b'; 'g'; 'g'; 'b'; 'v'; 'r'; 'r'; 'o'; 'g'; 'b'; 'g'; 'v'; 'b'; 'g'; 'v'; 'r'; 'o'; 'r'; 'b'; 'o'; 'r'; 'g'; 'r'; 'v'; 'v'; 'v'; 'b'; 'r'; 'o'; 'o'; 'o'; 'g'; 'o'; 'v'; 'r'; 'g'; 'b'; 'r'; 'g'; 'g'; 'r'; 'r'; 'o'; 'r'; 'b'; 'o'; 'o'; 'b'; 'b'; 'r'; 'b'; 'g'; 'r'; 'b'; 'g'; 'r'; 'g'; 'b'; 'g'; 'o'; 'r'; 'r'; 'g'; 'b'; 'v'; 'o'; 'b'; 'v'; 'o'; 'b'; 'o'; 'r'; 'b'; 'b'; 'g'; 'r'; 'g'; 'v'; 'o'; 'r'; 'b'; 'v'; 'g'; 'v'; 'g'; 'g'; 'r'; 'b'; 'b'; 'o'; 'b'; 'r'; 'g'; 'g'; 'o'; 'r'; 'b'; 'r'; 'v'; 'g'; 'g'; 'r'; 'o'; 'g'; 'v'; 'r'; 'g'; 'b'; 'g'; 'o'; 'o'; 'b'; 'v'; 'b'; 'g'; 'o'; 'v'; 'v'; 'o'; 'g'; 'g'; 'g'; 'g'; 'b'; 'v'; 'b'; 'r'; 'b'; 'v'; 'b'; 'g'; 'b'; 'o'; 'b'; 'v'; 'o'; 'r'; 'v'; 'b'; 'g'; 'g'; 'b']
let tst_ints = encode_tst_case tst_case 
let res = perform_walk_sorted 6 tst_ints
let () = Printf.printf "Part B: Test 5: %d == %d\n" res 5965
