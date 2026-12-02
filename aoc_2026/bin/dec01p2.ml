let rec read_update tbl file =
  match In_channel.input_line file with
  | Some line -> let id = int_of_string line in
                 let oc = Option.value (Hashtbl.find_opt tbl id) ~default: 0 in
                 let nc = oc + 1 in
                 Hashtbl.replace tbl id nc;
                 read_update tbl file
  | None -> tbl

let lotohi (_, na) (_, nb) = na - nb

let take3 stt =
  match List.take 3 stt with
  | [(it1, _); (it2, _); (it3, _)] -> (it1, it2, it3)
  | _ -> failwith "Oops"

let () =
  let tbl = In_channel.with_open_text "data/dec01.txt" (read_update (Hashtbl.create 512)) in
  let seq = Hashtbl.to_seq tbl |> List.of_seq |> List.sort lotohi in
  let ((b1, b2, b3), (t1, t2, t3)) = take3 seq, take3 (List.rev seq) in
  Printf.printf "%d\n%d\n" (t1 * t2 * t3) (b1 * b2 * b3)
