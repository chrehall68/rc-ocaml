let num n = print_endline (string_of_int n);;

let rec count ~from ~until =
  if from <= until then (num from; count ~until ~from:(from + 1)) else ();;
count ~from:1 ~until:3;;

(* labels in a different order from the parameters *)
let rec sum ~from ~until total =
  if from > until then total else sum ~until ~from:(from + 1) (total + from);;
num (sum ~from:1 ~until:10 0);;

(* mutual recursion, and a local recursive function *)
let rec ping ~count name = if count > 0 then (print_endline name; pong "pong" ~count:(count - 1)) else ()
and pong ~count name = if count > 0 then (print_endline name; ping "ping" ~count:(count - 1)) else ();;
ping ~count:4 "ping";;

let countdown step =
  let rec go ~left () = if left > 0 then (num left; go () ~left:(left - step)) else () in
  go ~left:6 ();;
countdown 2;;
