type command =
  | App of int
  | Mul of int
  | Div of int
  | Rep of (int * int)
  | Oct
  | Bksp

let buttons = [App 4; Mul 9; App 6; Div 2; Rep (1, 9); Mul 7; Rep (0, 9); Oct; Bksp]

let press disp = function
  | App x -> disp * 10 + x
  | Mul x -> disp * x
  | Div x -> disp / x
  | Rep (a, b) ->
     let (sa, sb, sd) = char_of_int (a + 48), char_of_int (b + 48), string_of_int disp in
     String.map (fun x -> if x = sa then sb else x) sd |> int_of_string
  | Oct  -> Printf.sprintf "%o" disp |> int_of_string
  | Bksp -> disp / 10

let rec gen past acc d =
  if d = 0
  then acc
  else let new' = Seq.map_product press (List.to_seq past) (List.to_seq buttons) |> List.of_seq
       in gen new' (new'::acc) (pred d)

let () =
  gen [0] [] 3 |> List.concat |> List.sort_uniq compare |> List.fold_left (+) 0 |> Printf.printf "%d\n"
