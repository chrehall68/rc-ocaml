let num n = print_endline (string_of_int n);;
let fl f = print_endline (string_of_float f);;
let show b = print_endline (string_of_bool b);;

fl 1.0;;
fl 1.5;;
fl 100.0;;
fl 1.5e-7;;
fl 123456789012.0;;
fl 1234567890123.0;;
(* exactly halfway, which rounds to even *)
fl 84688519406250.0;;
fl (-. 0.0);;

num (int_of_string "42");;
num (int_of_string "-42");;
num (int_of_string "+7");;
num (int_of_string "0x10");;
num (int_of_string "0b101");;
num (int_of_string "1_000");;
num (int_of_string "4611686018427387903");;
num (int_of_string "-4611686018427387904");;
num (int_of_string "0x7fffffffffffffff");;

fl (float_of_string "2.5");;
fl (float_of_string "1_000.5");;
fl (float_of_string "1e5");;
fl (float_of_string "inf");;
fl (float_of_string "0x10");;

show (bool_of_string "true");;
show (bool_of_string "false");;
