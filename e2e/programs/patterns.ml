let print_int n = print_endline (string_of_int n)

type shape = Empty | Circle of float | Dot | Rect of int * int
type wrapper = Wrap of int

(* constructors, constants and multi-case functions *)
let describe = function
  | Empty -> "empty"
  | Dot -> "dot"
  | Circle 0.0 -> "point circle"
  | Circle r -> string_of_float r
  | Rect (0, _) -> "flat"
  | Rect (_, 0) -> "thin"
  | Rect (w, h) -> string_of_int (w * h)

let () = print_endline (describe Empty)
let () = print_endline (describe Dot)
let () = print_endline (describe (Circle 0.0))
let () = print_endline (describe (Circle 2.5))
let () = print_endline (describe (Rect (0, 5)))
let () = print_endline (describe (Rect (5, 0)))
let () = print_endline (describe (Rect (3, 4)))

(* every kind of constant *)
let number = function 0 -> "zero" | -1 -> "minus one" | _ -> "many"
let letter = function 'a' -> 1 | 'b' -> 2 | _ -> 3
let truth = function true -> 1 | false -> 0
let word = function "hello there" -> 1 | "" -> 2 | _ -> 3
let () = print_endline (number 0)
let () = print_endline (number (-1))
let () = print_endline (number 7)
let () = print_int (letter 'b' * 10 + letter 'z')
let () = print_int (truth true * 10 + truth false)
let () = print_int (word "hello there" * 100 + word "" * 10 + word "x")

(* lists, recursion and nesting *)
let rec sum = function [] -> 0 | head :: tail -> head + sum tail
let rec length list = match list with [] -> 0 | _ :: rest -> 1 + length rest
let () = print_int (sum [1; 2; 3; 4])
let () = print_int (length ["a"; "b"; "c"])

type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree

let rec insert value tree =
  match tree with
  | Leaf -> Node (Leaf, value, Leaf)
  | Node (left, v, right) when value < v -> Node (insert value left, v, right)
  | Node (left, v, right) -> Node (left, v, insert value right)

let rec print_tree = function
  | Leaf -> ()
  | Node (left, v, right) ->
    print_tree left;
    print_int v;
    print_tree right

let () = print_tree (insert 2 (insert 9 (insert 1 (insert 5 Leaf))))

(* failing partway through a pattern, then trying the next case *)
let pick pair =
  match pair with
  | (Some 1, Some 2) -> "both"
  | (Some 1, _) -> "first"
  | (_, Some 2) -> "second"
  | (Some x, None) when x > 5 -> "big"
  | _ -> "neither"
let () = print_endline (pick (Some 1, Some 2))
let () = print_endline (pick (Some 1, Some 3))
let () = print_endline (pick (Some 4, Some 2))
let () = print_endline (pick (Some 6, None))
let () = print_endline (pick (None, None))

(* matches in the middle of other expressions, and inside each other *)
let combine a b =
  100 + (match a with
         | Some x -> (match b with Some y when y > x -> y | Some _ -> x | None -> 0)
         | None -> -1)
let () = print_int (combine (Some 1) (Some 2))
let () = print_int (combine (Some 3) (Some 2))
let () = print_int (combine None None)
let (first, second) = (7, Some (match Dot with Dot -> 8 | _ -> 9))
let () = print_int first

(* units, aliases, captures and patterns that can't fail *)
let () =
  match print_endline "scrutinee" with
  | () -> print_endline "unit"
let () =
  match Some (3, 4) with
  | Some ((a, _) as pair) when a > 0 ->
    let add () = match pair with (x, y) -> x + y + a in
    print_int (add ())
  | _ -> ()
let unwrap (Wrap n) = n
let (Wrap inner) = Wrap 12
let () = print_int (unwrap (Wrap 30) + inner)
let () =
  for i = 1 to 3 do
    match i with
    | 2 -> print_endline "two"
    | _ -> print_int i
  done
let float_of = function Some f -> f | None -> 0.5
let () = print_endline (string_of_float (float_of (Some 1.25) +. float_of None))
