let _dist wp_s a b =
  let len = String.length wp_s in
  if a = b then len
  else (let i_a = String.index wp_s a in
        let i_b = String.index wp_s b in
        if i_a < i_b then i_b - i_a
        else i_b + len - i_a)

let _group path_l =
  let f acc x = match (acc, x) with
    | ((y, c)::accc, x) when y = x -> (y, c + 1)::accc
    | _, x -> (x, 1)::acc
  in List.sort compare path_l |> List.fold_left f []

let fold_path s = String.to_seq s |> List.of_seq |> _group

let pick_furthest wp_s this_point points =
  let max_dist_of ((prev_max_dist, _) as past) candidate_point =
    let this_dist = _dist wp_s this_point candidate_point in
    if this_dist > prev_max_dist then (this_dist, candidate_point) else past in
  List.fold_left max_dist_of (0, '_') points |> snd

let rec travel wp_s this_point = function
  | [] -> 0
  | folded_path ->
     let next_point = List.map fst folded_path |> pick_furthest wp_s this_point in
     let this_d = _dist wp_s this_point next_point in
     let this_n = List.assoc next_point folded_path in
     let rem_path = List.remove_assoc next_point folded_path in
     this_d + (_dist wp_s next_point next_point) * (this_n - 1) + travel wp_s next_point rem_path

let () =
  let line = In_channel.with_open_text "data/dec02.txt" In_channel.input_line in
  let program = Option.value line ~default: "" in
  let travelled = travel "roygbv" 'r' (fold_path program) in
  Printf.printf "%d\n" travelled
