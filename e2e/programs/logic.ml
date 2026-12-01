let show b = print_endline (string_of_bool b);;
(* prints its name, to show which operands are evaluated *)
let say name value = print_endline name; value;;

show (say "a" false && say "not evaluated" true);;
show (say "b" true && say "c" false);;
show (say "d" true || say "not evaluated" false);;
show (say "e" false || say "f" true);;
show (not true);;
show (1 < 2 && not (2 < 1) || false);;

(* as values, both operands are evaluated *)
let both = (&&);;
show (both false (say "evaluated" true));;
