let first = read_line ();;
let empty = read_line ();;
let number = int_of_string (read_line ());;
let last = read_line ();;
print_endline first;;
print_endline empty;;
print_endline (string_of_int (number * 2));;
(* the last line has no newline after it *)
print_endline last;;
