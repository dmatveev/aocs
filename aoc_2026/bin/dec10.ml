let regions fname =
  let reg2mat seq = let mat = seq
                              |> Seq.map (fun s -> String.to_seq s |> Array.of_seq)
                              |> Array.of_seq in
                    let rows = Array.length mat in
                    let cols = Array.length mat.(0) in mat, rows, cols in
  let rec read_line acc c = match In_channel.input_line c with
    | Some "" -> (reg2mat acc) :: (read_line (Seq.empty) c)
    | Some s -> read_line (Seq.return s |> Seq.append acc) c
    | None -> [reg2mat acc]
  in In_channel.with_open_text fname (read_line Seq.empty)

let sections (m, rows, cols) =
  let (past, sns) = ref 1, ref [] in
  for c = 1 to cols - 1 do
    let all = ref true in
    for r = 0 to rows - 1 do all := !all && m.(r).(c) = '#' done;
    if !all then (sns := (!past, c - 1) :: !sns; past := c + 1)
  done;
  List.rev !sns

let lrtb = [(0, -1); (0, 1); (-1, 0); (1, 0)]

let trace m rows (cols_from, cols_to) robot =
  let mem = Array.make_matrix rows (cols_to - cols_from + 1) (-1) in
  let test (r, c) = let x = m.(r).(c) in (x = '.' || x = 'S') && mem.(r).(c - cols_from) = -1 in
  let next (r, c) = lrtb |> List.map (fun (dr, dc) -> (r + dr, c + dc)) |> List.filter test in
  let rec impl = function
    | ((r, c), d)::pts ->
       if m.(r).(c) = 'S' then d
       else (mem.(r).(c - cols_from) <- d;
             impl (next (r, c) |> List.map (fun p -> (p,d+1)) |> List.append pts))
    | [] -> -1 in
  impl [(robot, 0)]

let solve (m, rows, cols) = 
  let pos_of x (cols_from, cols_to) =
    let xpos = ref (-1, -1) in
    for r = 0 to rows - 1 do
      for c = cols_from to cols_to do if m.(r).(c) = x then xpos := r, c; done;
    done;
    !xpos in
  let solve_section s = pos_of '@' s |> trace m rows s in
  sections (m, rows, cols) |> List.map solve_section |> List.fold_left (+) 0

let () =
  let rr = regions "data/dec10.txt" in
  let x = List.map solve rr |> List.fold_left ( * ) 1 in
  Printf.printf "%d\n" x
