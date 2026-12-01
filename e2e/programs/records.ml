type point = {x : int; y : int}
type person = {name : string; mutable age : int; pos : point}
type 'a box = {mutable contents : 'a; label : string}
type shape = Circle of point | Named of person

let p = {x = 1; y = 2}
let () = print_endline (string_of_int (p.x))
let () = print_endline (string_of_int (p.y))

(* field order in the literal doesn't matter *)
let q = {y = 10; x = 20}
let () = print_endline (string_of_int (q.x - q.y))

let bob = {name = "bob"; age = 30; pos = p}
let () = bob.age <- bob.age + 1
let () = print_endline (string_of_int (bob.age))
let () = print_endline (string_of_int (bob.pos.y))

(* with *)
let moved = {p with y = 99}
let () = print_endline (string_of_int moved.x)
let () = print_endline (string_of_int moved.y)
let () = print_endline (string_of_int (p.y))

(* patterns *)
let sum {x; y} = x + y
let () = print_endline (string_of_int (sum q))
let only_x {x; _} = x
let () = print_endline (string_of_int (only_x p))
let describe = function
  | {x = 0; y} -> y
  | {x; y = 0} -> x * 100
  | {x; y} -> x + y
let () = print_endline (string_of_int (describe {x = 0; y = 5}))
let () = print_endline (string_of_int (describe {x = 3; y = 0}))
let () = print_endline (string_of_int (describe {x = 3; y = 4}))

(* polymorphic and mutable *)
let b = {contents = 1; label = "int"}
let () = b.contents <- b.contents + 41
let () = print_endline (string_of_int (b.contents))
let sb = {contents = "hi"; label = "string"}
let () = print_endline sb.contents; print_endline sb.label

(* within variants *)
let where = function
  | Circle {x; y} -> x * y
  | Named {pos = {x; _}; _} -> x
let () = print_endline (string_of_int (where (Circle {x = 6; y = 7})))
let () = print_endline (string_of_int (where (Named bob)))

(* shared mutation and comparison *)
let alias = bob
let () = alias.age <- 50
let () = print_endline (string_of_int (bob.age))
let () = print_endline (string_of_bool (p = {x = 1; y = 2}))
let () = print_endline (string_of_bool (p < moved))
let () = print_endline (string_of_bool (p == p))

(* in closures *)
let make n = {x = n; y = n * 2}
let () = print_endline (string_of_int (make 4).y)
