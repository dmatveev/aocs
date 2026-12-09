let step n s = s
               |> Seq.drop (n - 1) |> Seq.take n
               |> List.of_seq |> List.rev |> List.to_seq
               |> Seq.append s

let () =
  let s = ref "scqtfwkp" in
  let i = ref 1 in
  let (start, len) = (1324, 16) in
  while String.length !s < start + len do
    s := String.to_seq !s |> step !i |> String.of_seq;
    i := !i + 1;
  done;
  Printf.printf "%s\n" (String.sub !s (start - 1) len)
  
