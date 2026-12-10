let load_matrix fname =
  let lines = In_channel.with_open_text fname In_channel.input_lines in
  let (rows, cols) = lines |> List.length, List.hd lines |> String.length in
  let to_row = fun s -> String.to_seq s |> List.of_seq |> Array.of_list in
  let m = List.map to_row lines |> Array.of_list in (m, rows, cols)

type direction = Left | Right | Up | Down

type port = Open | Closed | Undef

let oneof x a b = x = a || x = b

let point = function | '-', s when oneof s Left  Right -> Open
                     | '|', s when oneof s Up    Down  -> Open
                     | 'F', s when oneof s Right Down  -> Open
                     | '7', s when oneof s Left  Down  -> Open
                     | 'L', s when oneof s Up    Right -> Open
                     | 'J', s when oneof s Up    Left  -> Open
                     | '.', _ -> Undef
                     | _      -> Closed

let usec = function | '|' -> 2
                    | '-' -> 3
                    | 'F' -> 5
                    | '7' -> 7
                    | 'L' -> 11
                    | 'J' -> 13
                    | _ -> 0

let wire (lef, rig, top, bot) =
  let to_point s d = s |> Option.map (fun s' -> point (s', d)) |> Option.value ~default: Closed in
  let pass oo cc = match (oo, cc) with
    | (Open, Open), _                -> true
    | _           , (Closed, Closed) -> true
    | _ -> false in
  match to_point lef Right, to_point rig Left, to_point top Down, to_point bot Up with
  | l, r, t, b when pass (l, t) (r, b) -> Some 'J'
  | l, r, t, b when pass (r, t) (l, b) -> Some 'L'
  | l, r, t, b when pass (l, b) (r, t) -> Some '7'
  | l, r, t, b when pass (r, b) (l, t) -> Some 'F'
  | l, r, t, b when pass (l, r) (t, b) -> Some '-'
  | l, r, t, b when pass (t, b) (l, r) -> Some '|'
  | _ -> None

let () =
  let (board, rows, cols) = load_matrix "data/dec09.demo.txt" in
  let within r c = r >= 0 && r < rows && c >= 0 && c < cols in
  let maybe r c = if within r c then Some board.(r).(c) else None in

  let nh r c = let lef = maybe  r      (c - 1) in
               let rig = maybe  r      (c + 1) in
               let top = maybe (r - 1)  c      in
               let bot = maybe (r + 1)  c      in
               (lef, rig, top, bot) in

  let rec refine f =
    let upd = ref false in
    let time = ref 0 in
    for r = 0 to rows - 1 do
      for c = 0 to cols - 1 do
        if board.(r).(c) = '.' then
          (let v = f (nh r c) in
           board.(r).(c) <- Option.value v ~default: '.';
           upd := !upd || Option.is_some v);
        time := !time + (board.(r).(c) |> usec) * (1 + r + 1000 *c)
      done;
    done;
    if !upd then refine f else !time in

  Printf.printf "%d\n" (refine wire);
  board |> Array.iter (fun x -> Array.iter print_char x |> print_newline)
