let num n = print_endline (string_of_int n);;

let one () = 1;;
num (one ());;
num (one () + one ());;

(* the body only runs when applied, and runs every time *)
let hello () = print_endline "hello";;
print_endline "defined";;
hello ();;
hello ();;

(* a () parameter alongside others, and with captures *)
let base = 10;;
let add x () y = x + y + base;;
num (add 1 () 2);;

let make_greeter name = fun () -> print_endline name;;
let greet = make_greeter "captured";;
greet ();;

let rec forever_until go () = if go then forever_until false () else print_endline "done";;
forever_until true ();;

let run f = f ();;
num (run one);;
