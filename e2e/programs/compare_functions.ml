(* like OCaml, this fails when the program runs *)
let eq a b = a = b;;
let f x = x;;
print_endline "before";;
print_endline (string_of_bool (eq f f));;
print_endline "not reached";;
