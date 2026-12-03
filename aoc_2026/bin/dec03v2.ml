let load_matrix fname =
  let lines = In_channel.with_open_text fname In_channel.input_lines in
  let (rows, cols) = lines |> List.length, List.hd lines |> String.length in
  let to_row = fun s -> String.to_seq s |> List.of_seq |> Array.of_list in
  let m = List.map to_row lines |> Array.of_list in (m, rows, cols)

let test m r c s =
  let e = s - 1 in
  let (i, j, k, l) = m.(r).(c), m.(r).(c + e), m.(r + e).(c), m.(r + e).(c + e) in
  i = '#' && i = j && i = k && i = l

let solve (m, rows, cols) =
  let count = ref 0 in

  for r = 0 to rows - 1 do
    for c = 0 to cols - 1 do
      match m.(r).(c) with
      | '#' -> for s = 2 to min (rows - r) (cols - c) do
                 if test m r c s then incr count else ()
               done;
      | _   -> ();
    done;
  done;
  Printf.printf "%d\n" !count

let () = load_matrix "data/dec03.txt" |> solve
