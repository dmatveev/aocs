type command =
  | App of int
  | Mul of int
  | Div of int
  | Rep of (int * int)
  | Oct
  | Bksp

let press disp = function
  | App x -> disp * 10 + x
  | Mul x -> disp * x
  | Div x -> disp / x
  | Rep (a, b) ->
     let (sa, sb, sd) = char_of_int (a + 48), char_of_int (b + 48), string_of_int disp in
     String.map (fun x -> if x = sa then sb else x) sd |> int_of_string
  | Oct  -> Printf.sprintf "%o" disp |> int_of_string
  | Bksp -> disp / 10

let buttons = [App 4; Mul 9; App 6; Div 2; Rep (1, 9); Mul 7; Rep (0, 9); Oct; Bksp]

let rec gen (mem, s) = function
  | x when x > 9999 -> ()
  | x when mem.(x)  -> ()
  | x -> mem.(x) <- true;
         s := !s + x;
         buttons |> List.map (press x) |> List.iter (gen (mem, s));
         ()

let () =
  let mem = Array.make 10000 false in
  let s = ref 0 in
  gen (mem, s) 0;
  Printf.printf "%d\n" !s
