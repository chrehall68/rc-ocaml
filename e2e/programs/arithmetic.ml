let num n = print_endline (string_of_int n);;
let fl f = print_endline (string_of_float f);;

num (7 + 3 * 2);;
num (10 - 25);;
num (17 / 5);;
num ((-17) / 5);;
num (17 mod 5);;
num ((-17) mod 5);;
num (12 lxor 10);;
let x = 9;;
num (-x);;
num (~+ x);;

(* ints have 63 bits, so they wrap around *)
let max_int = 4611686018427387903;;
num max_int;;
num (max_int + 1);;
num (-(max_int + 1));;
num (max_int * 2);;

(* floats keep double precision *)
fl (0.1 +. 0.2);;
fl 123456789012.0;;
fl 1e22;;
fl (7.0 /. 2.0);;
fl (-. 2.5);;
fl (1.0 /. 0.0);;
fl (float_of_int 3 *. 1.5);;
num (int_of_float 2.9);;
num (int_of_float (-. 2.9));;
