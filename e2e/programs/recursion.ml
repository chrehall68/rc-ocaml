let num n = print_endline (string_of_int n);;
let show b = print_endline (string_of_bool b);;

let rec fact n = if n <= 1 then 1 else n * fact (n - 1);;
num (fact 15);;

let rec fib n = if n < 2 then n else fib (n - 1) + fib (n - 2);;
num (fib 20);;

let rec even n = if n = 0 then true else odd (n - 1)
and odd n = if n = 0 then false else even (n - 1);;
show (even 10);;
show (odd 10);;

(* a local recursive function that captures *)
let sum_to limit step =
  let rec go i total = if i > limit then total else go (i + step) (total + i) in
  go 0 0;;
num (sum_to 100 1);;
num (sum_to 100 7);;

let rec apply_times n f x = if n = 0 then x else apply_times (n - 1) f (f x);;
num (apply_times 10 (fun x -> x * 2) 1);;
