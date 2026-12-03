let rec travel waypoints program d =
  match (waypoints (), program) with
  | (Seq.Cons (wp, wps)) , (p::_ ) when wp <> p -> travel wps program (d + 1)
  | (Seq.Cons (wp, wps)) , (p::ps) when wp =  p -> travel wps ps      (d + 1)
  | _ , [] -> d
  | _ , _  -> failwith "No way!"

let () =
  let waypoints = String.to_seq "oygbvr" |> Seq.cycle in
  let line = In_channel.with_open_text "data/dec02.txt" In_channel.input_line in
  let program = Option.value line ~default: "" in
  let travelled = travel waypoints (String.to_seq program |> List.of_seq) 0 in
  Printf.printf "%d\n" travelled
