type guide = At of (int * int)
           | From of (int * int) * string
           | Between of (string * string)

let parse_offset s = match String.split_on_char ',' s with
  | [dx; dy] -> int_of_string dx, int_of_string dy
  | _ -> failwith "Couldn't parse"

let parse s = match String.split_on_char ' ' s with
  | [k; "is"; "at"; sxsy]   -> k, At (parse_offset sxsy)
  | [k; "is"; oft; "from"; r] -> k, From ((parse_offset oft), r)
  | [k; "is"; "between"; r1; "and"; r2] -> k, (Between (r1, r2))
  | _ -> failwith "Unknown instruction"

let rec eval tbl k =
  match Hashtbl.find tbl k with
  | At p -> p
  | From ((dx, dy), f) -> let (fx, fy) = eval tbl f in (fx + dx, fy + dy)
  | Between (a, b) -> let (ax, ay) = eval tbl a in
                      let (bx, by) = eval tbl b in
                      ((ax + bx) / 2), ((ay + by) / 2)

let p (x, y) = Printf.printf "%d,%d\n" x y

let () =
  let lines = In_channel.with_open_text "data/dec07.txt" In_channel.input_lines in
  let tbl = Hashtbl.create 2048 in
  List.iter (fun s -> let (k, g) = parse s in Hashtbl.replace tbl k g) lines;
  eval tbl "SHOVEL" |> p;
