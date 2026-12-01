let x = 3_000_000_000;;
let y = false;;

if y then
  print_endline (string_of_int x)
else
  (
    let x = 
      let y = 3 in
      let z = 4 in
      y + z
    in print_endline(string_of_int x)
  )

  ;;

let f x = x + 33;;

print_endline(string_of_int (f 42));;

let negate x = 0-x;;

print_endline(string_of_int (negate 44));;
print_endline(string_of_int (negate 44));;

let y = 33;;
let capturing x = x + y;;
print_endline (string_of_int (capturing 2));;
let multiarg a b c = a + b * c;;
print_endline (string_of_int (multiarg 3 4 5));;
print_endline (string_of_int (multiarg 6 7 8));;


let capturer x = 
  fun y -> x + y
let x = capturer 5;;
print_endline (string_of_int (x 8));;
let x = capturer 8;;
print_endline (string_of_int (x 8));;
let x = capturer 9;;
print_endline (string_of_int (x 8));;