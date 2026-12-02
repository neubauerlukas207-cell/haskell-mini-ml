let rec length xs = match xs with
  | [] -> 0
  | _ :: rest -> 1 + length rest
;;
length [1; 2; 3] + true;;
