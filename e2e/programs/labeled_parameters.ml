(* calls to functions whose type is only known from the call itself *)
let num n = print_endline (string_of_int n);;

let use f = f ~a:10 ~b:3;;
let sub ~a ~b = a - b;;
num (use sub);;

let mixed f = f 1 ~scale:10 2;;
num (mixed (fun x ~scale y -> (x + y) * scale));;

(* the same function can be given in another order than its call *)
let swapped f = f ~b:3 ~a:10;;
let sub_b_first ~b ~a = a - b;;
num (swapped sub_b_first);;

(* partially applying an unknown function *)
let first f = f ~a:100;;
let rest = first sub;;
num (rest ~b:1);;

let rec repeat f n = if n > 0 then (num (f ~value:n); repeat f (n - 1)) else ();;
repeat (fun ~value -> value * value) 3;;
