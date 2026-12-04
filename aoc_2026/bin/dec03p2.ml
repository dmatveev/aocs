let load_matrix fname =
  let lines = In_channel.with_open_text fname In_channel.input_lines in
  let (rows, cols) = lines |> List.length, List.hd lines |> String.length in
  let to_row = fun s -> String.to_seq s |> List.of_seq |> Array.of_list in
  let m = List.map to_row lines |> Array.of_list in (m, rows, cols)

let test_rot m r c s rows cols =
  let n = ref 0 in
  let e = s - 1 in
  let within row col = row >= 0 && row < rows && col >= 0 && col < cols in
  let check ir ic jr jc kr kc lr lc =
    if within ir ic && within jr jc && within kr kc && within lr lc
       then let (i, j, k, l) = m.(ir).(ic), m.(jr).(jc), m.(kr).(kc), m.(lr).(lc) in
            if i = '#' && i = j && i = k && i = l then incr n else ()
    else () in
  for rot = 0 to e - 1 do
    let (jr, jc) =  r +         rot ,  c + e - abs rot in
    let (kr, kc) =  r + e - abs rot ,  c     -     rot in
    let (lr, lc) = kr +       + rot , kc + e - abs rot in
    check r c jr jc kr kc lr lc
  done;
  !n

let solve (m, rows, cols) =
  let count = ref 0 in
  for r = 0 to rows - 1 do
    for c = 0 to cols - 1 do
      match m.(r).(c) with
      | '#' -> for s = 2 to min rows cols do
                 count := !count + test_rot m r c s rows cols;
               done
      | _   -> ();
    done;
  done;
  Printf.printf "%d\n" !count

let () = load_matrix "data/dec03.txt" |> solve


(*             rot=1                    rot=-2
     s=4       (cw)         s=7         (ccw)

     .i..j     .i...        .......     ....j..
     .....     ....j        .......     .......
     .....  >  .....        i.....j  >  i......
     .k..l     k....        .......     .......
     .....     ...l.        .......     ......l
                            .......     .......
                            .......     ..k....

                            k     l

     .ij.  > .i..     ....  > ..j.
     .kl.    .kj.     .ij.    .il.
     ....    ..l.     .kl.    .k..
 *)
