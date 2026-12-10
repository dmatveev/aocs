(* 0: 0,1,2,3..s
 * 1: 0,1,2,3..s+1
 * 2: 0,1,2,3..s+1+2
 * 3: 0,1,2,3..s+1+2+3
 * 4: 0,1,2,3..s+1+2+3+4
 * i: 0,1,2,3..s+sum(1..i)
 * for all x in(0..len), what i produces (j=start+x)?
 * str[j] = 
 *)

let rec gen prev_s prev_l target_start len i =
  if prev_l > target_start - 1 + len
  then (prev_s, target_start)
  else let suff = String.sub prev_s 1 i in
       let this = 
       gen (String.drop_ 1 prev_s ^ suff) (prev_l + i) (target_start - 1) len (i + 1)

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
