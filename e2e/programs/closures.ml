let rec fib x = 
  if x <= 0 then 1 else
    fib (x-1) + fib (x-2)

let adder a b = a + b

let customDeferred v = 
  let result = fib v in
  fun y -> result + y

let print_and_bool b = 
  print_endline (string_of_bool b);
  b

let x = 
  print_endline (string_of_int (fib 4));
  let add3 = adder 3 in
  print_endline (string_of_int (add3 1));
  print_endline (string_of_int (add3 2));
  let add4 = adder 4 in
  print_endline (string_of_int (add4 1));
  print_endline (string_of_int (add4 2));
  let deferredFibPlus = customDeferred 20 in
  print_endline (string_of_int (deferredFibPlus 0));
  print_endline (string_of_int (deferredFibPlus 1));
  (* short circuiting *)
  if print_and_bool false && print_and_bool true then print_endline "impossible" else print_endline "should've just printed the false!";
  if print_and_bool true || print_and_bool false then print_endline "should've just printed the true!" else print_endline "impossible"


  
