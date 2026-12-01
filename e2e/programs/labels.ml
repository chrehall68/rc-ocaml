let num n = print_endline (string_of_int n);;

let sub ~a ~b = a - b;;
num (sub ~a:10 ~b:3);;
num (sub ~b:3 ~a:10);;

(* applying some of the labels, in either order *)
let from_ten = sub ~a:10;;
num (from_ten ~b:4);;
let minus_one = sub ~b:1;;
num (minus_one ~a:5);;

(* labels mixed with positional parameters *)
let mix ~scale x ~offset y = scale * (x + y) + offset;;
num (mix ~scale:2 3 ~offset:1 4);;
num (mix 3 4 ~offset:1 ~scale:2);;
let partial = mix ~offset:100;;
num (partial ~scale:3 1 2);;

(* punned arguments, and a label bound to a different name *)
let a = 7;;
let b = 2;;
num (sub ~b ~a);;
let double ~value:v = v * 2;;
num (double ~value:21);;

let g = sub;;
num (g ~b:1 ~a:9);;
