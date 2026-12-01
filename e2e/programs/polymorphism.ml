(* polymorphic values that are bound once and used at several types *)
let print_int n = print_endline (string_of_int n)
let show b = print_endline (string_of_bool b)

type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree
type ('a, 'b) either = Left of 'a | Right of 'b | Neither

let none = None
let nil = []
let leaf = Leaf
let neither = Neither
let pair = (None, 1)
let nested = Some (nil, [None])
let identity = ((fun x -> x), nil)

(* options and lists *)
let get = function Some n -> n | None -> 0
let () = print_int (get none)
let () = show (none = Some "a")
let () = show (none < Some 1.5)
let () = print_int (match 1 :: nil with n :: _ -> n | [] -> 0)
let () = print_endline (match "a" :: nil with s :: _ -> s | [] -> "")

(* user defined types, including ones with two parameters *)
let () = show (leaf < Node (Leaf, 1, Leaf))
let () = show (leaf = Node (Leaf, 'a', Leaf))
let left = Left 3
let () = show (left = Left 3)
let () = show (left = Right "three")
let () = show (neither = Left true)

(* inside tuples and other constructors *)
let (first, second) = pair
let () = print_int (get first + second)
let () = show (first = Some true)
let () = show (pair = (Some 'x', 1))
let () =
  match nested with
  | Some (list, [item]) ->
    show (1 :: list = [1]);
    show (item = Some 2.0)
  | _ -> ()
let (id, empty) = identity
let () = print_int (id 4)
let () = print_endline (id "four")
let () = show (true :: empty = [true])

(* captured by closures, and bound locally *)
let fst_of (a, _) = a
let uses () =
  show (none = Some 'c');
  show (nil = [2.5]);
  print_int (get (fst_of pair))
let () = uses ()

let () =
  let x = None and y = (Leaf, []) in
  let check () = x = Some 1 in
  show (check ());
  show (x = Some "one");
  match y with
  | (tree, list) ->
    show (tree = Node (Leaf, 1, Leaf));
    show ("s" :: list = ["s"])
