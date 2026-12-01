let show b = print_endline (string_of_bool b)

(* destructuring *)
let (a, b, c) = (1, 2.5, "three")
let () = print_endline (string_of_int a)
let () = print_endline (string_of_float b)
let () = print_endline c

(* nested, with wildcards, aliases and units *)
let ((d, _), (((), e) as pair)) = ((true, 'x'), ((), 7))
let () = show d
let () = print_endline (string_of_int e)
let () = show (pair = ((), 7))

(* parameters *)
let add (x, y) = x + y
let () = print_endline (string_of_int (add (3, 4)))
let swap (x, y) = (y, x)
let (f, g) = swap (1, "one")
let () = print_endline f
let () = print_endline (string_of_int g)
let (h, i) = swap (false, 2.0)
let () = print_endline (string_of_float h)
let () = show i

(* elements that are functions, captured by closures *)
let (inc, offset) = ((fun n -> n + 1), 10)
let use () = inc offset
let () = print_endline (string_of_int (use ()))

(* local bindings *)
let () =
  let (x, y) = (5, 6) and z = 7 in
  print_endline (string_of_int (x * y + z))

(* comparisons *)
let () = show ((1, "a") = (1, "a"))
let () = show ((1, "a") <> (1, "b"))
let () = show ((1, 5) < (2, 0))
let () = show ((2, 0) <= (1, 5))
let () = show ((1, (2, 3)) > (1, (2, 2)))
let () = show ((1, 2) >= (1, 2))
let () = show ((0.0 /. 0.0, 1) = (0.0 /. 0.0, 1))
let () = show ((0.0 /. 0.0, 1) < (0.0 /. 0.0, 2))
let () = show ((1, inc) = (2, inc))
let t = (1, 2)
let () = show (t == t)
let () = show (t != (1, 2))

(* comparisons where the type isn't known *)
let less x y = x < y
let () = show (less (1, 'a') (1, 'b'))
