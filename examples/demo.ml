(* Ukázkový program pro Mini-ML.
   Deklarace "let" se jen definují, hodnoty výrazů za ";;" se vypíšou. *)

let rec fact n = if n == 0 then 1 else n * fact (n - 1)

let squares = map (fun x -> x * x) (range 1 10)

let rec qsort xs = match xs with
  | [] -> []
  | pivot :: rest ->
      qsort (filter (fun x -> x < pivot) rest)
      @ [pivot]
      @ qsort (filter (fun x -> x >= pivot) rest)

let twice f x = f (f x)

let pair_up x = (x, x)
;;

fact 20;;
squares;;
sum squares;;
qsort [5; 3; 8; 1; 9; 2; 7];;
twice (fun x -> x * 3) 7;;

(* let-polymorfismus: id se použije s int i s bool *)
let id x = x in (id 42, id true);;

compose (fun x -> x + 1) (fun x -> x * 2) 5;;
zip [1; 2; 3] [true; false; true];;
pair_up [1];;

(* rekurze přes kombinátor pevného bodu *)
fix (fun self n -> if n < 2 then n else self (n - 1) + self (n - 2)) 20;;
