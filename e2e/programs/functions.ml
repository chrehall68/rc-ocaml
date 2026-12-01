let num n = print_endline (string_of_int n);;

let inc x = x + 1;;
num (inc 41);;

let id = fun x -> x;;
num (id 7);;
print_endline (id "polymorphic");;

let add x y = x + y;;
let add3 = add 3;;
num (add3 4);;

(* captures of every kind of value *)
let int_value = 5;;
let float_value = 2.5;;
let bool_value = true;;
let char_value = 'z';;
let string_value = "captured";;
let unit_value = ();;
let everything x =
  print_endline string_value;
  print_endline (string_of_float float_value);
  print_endline (string_of_bool bool_value);
  print_endline (string_of_bool (char_value = 'z'));
  let u = unit_value in
  num (int_value + x);;
everything 1;;

let compose f g x = f (g x);;
num (compose inc add3 10);;

let nested a = fun b -> fun c -> a * 100 + b * 10 + c;;
num (nested 1 2 3);;

(* each closure keeps the value of the loop variable it was made with *)
for i = 1 to 3 do
  let show_i n = num (i * 10 + n) in
  show_i 0
done;;

(* a binding shadowing a predefined function *)
let not x = x + 100;;
num (not 1);;
