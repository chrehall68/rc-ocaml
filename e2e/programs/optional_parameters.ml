let print_int n = print_endline (string_of_int n)

(* omitted, passed with ~, and passed as an option with ? *)
let add ?(amount = 1) n = n + amount
let () = print_int (add 10)
let () = print_int (add ~amount:5 10)
let () = print_int (add ?amount:None 10)
let () = print_int (add ?amount:(Some 7) 10)
let () = print_int (add 10 ~amount:3)

(* punning *)
let () = let amount = 100 in print_int (add ~amount 1)
let () = let amount = Some 200 in print_int (add ?amount 1)

(* without a default, the body sees the option *)
let describe ?name () =
  match name with
  | Some n -> n
  | None -> "anonymous"
let () = print_endline (describe ())
let () = print_endline (describe ~name:"someone" ())

(* the default is only evaluated when needed, and each time it is *)
let noisy ?(x = (print_endline "default"; 4)) () = x
let () = print_int (noisy ())
let () = print_int (noisy ~x:9 ())
let () = print_int (noisy ())

(* defaults can use earlier parameters and captured values *)
let base = 1000
let sum ?(a = base) ?(b = a + 1) c = a + b + c
let () = print_int (sum 0)
let () = print_int (sum ~a:1 0)
let () = print_int (sum ~b:2 0)
let () = print_int (sum ~b:2 ~a:3 4)

(* a default can refer to an outer value with the same name as the parameter *)
let width = 6
let area ?(width = width * 2) height = width * height
let () = print_int (area 3)
let () = print_int (area ~width:1 3)

(* other types of default *)
let show ?(flag = true) ?(ratio = 1.5) ?(label = "ratio") () =
  print_endline (string_of_bool flag);
  print_endline (string_of_float ratio);
  print_endline label
let () = show ()
let () = show ~label:"other" ~flag:false ~ratio:2.0 ()
let first ?(values = [1; 2]) () = match values with v :: _ -> v | [] -> 0
let () = print_int (first () + first ~values:[40] ())

(* mixed with labels, recursion and partial application *)
let scale ~factor ?(offset = 0) n = factor * n + offset
let () = print_int (scale ~factor:3 4)
let () = print_int (scale 4 ~offset:1 ~factor:3)
let triple = scale ~factor:3
let () = print_int (triple 5)

let rec count ?(step = 1) n = if n < 1 then 0 else 1 + count ~step (n - step)
let () = print_int (count 10)
let () = print_int (count ~step:3 10)

(* a function whose type is only known from how it's called *)
let use f = f ?x:(Some 2) 1
let () = print_int (use (fun ?(x = 0) y -> x * 10 + y))
