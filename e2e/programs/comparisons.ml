let show b = print_endline (string_of_bool b);;
let nan = 0.0 /. 0.0;;

(* operands with known types *)
show (1 = 1);;
show (2 <> 2);;
show (3 < 4);;
show (4000000000 > 3999999999);;
show (false < true);;
show ('a' >= 'b');;
show ("abc" <= "abd");;
show ("a" = "a");;
show (nan = nan);;
show (nan <> nan);;
show (nan < 1.0);;
show (nan > 1.0);;
show (-. 0.0 = 0.0);;
show (() = ());;

(* operands whose type isn't known when compiling *)
let eq a b = a = b;;
let lt a b = a < b;;
let ge a b = a >= b;;
let same a b = a == b;;
let max a b = if a > b then a else b;;
show (eq 1000 1000);;
show (eq "x" "y");;
show (lt 1.0 2.0);;
show (lt nan 1.0);;
show (ge nan 1.0);;
show (eq nan nan);;
show (lt false true);;
show (lt 'b' 'a');;
show (eq () ());;
show (same 1000 (999 + 1));;
show (eq [||] [||]);;
print_endline (string_of_int (max 3 9));;
print_endline (max "pear" "apple");;

let identity x = x;;
show (identity == identity);;
