(* Constructed values can't be taken apart yet, so they're checked by comparing *)
let show b = print_endline (string_of_bool b)

type shape = Empty | Circle of float | Dot | Rect of int * int | Unit of unit

(* constant constructors come first, then each group is in declaration order *)
let () = show (Empty < Dot)
let () = show (Dot < Circle 1.0)
let () = show (Circle 9.0 < Rect (0, 0))
let () = show (Rect (1, 2) < Rect (1, 3))
let () = show (Rect (1, 2) = Rect (1, 2))
let () = show (Circle 1.0 = Circle 2.0)
let () = show (Unit () = Unit ())

(* physical equality *)
let () = show (Dot == Dot)
let () = show (Dot == Empty)
let () = show (Circle 1.0 != Circle 1.0)

(* polymorphic types *)
type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree

let leaf v = Node (Leaf, v, Leaf)
let () = show (Node (leaf 1, 2, Leaf) = Node (leaf 1, 2, Leaf))
let () = show (Node (Leaf, "a", Leaf) < leaf "b")

(* predefined options and lists *)
let () = show (None < Some 0)
let () = show (Some (Some 'a') = Some (Some 'a'))
let () = show ([] < [1])
let () = show ([1; 2; 3] = 1 :: 2 :: [3])
let () = show ([1; 2] < [1; 3])
let () = show ([Some 1.5; None] > [Some 1.5])

(* captured by closures, and passed through functions *)
let wrapped = Some 5
let is_wrapped x = x = wrapped
let () = show (is_wrapped (Some 5))
