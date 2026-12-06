let rec consume_update read_l code_l acc = match read_l, code_l with
  | (r::rr), (c::cc) when c = '?' -> consume_update rr cc (r::acc)
  | (r::rr), (c::cc) when r = '?' -> consume_update rr cc (c::acc)
  | (r::rr), (c::cc) when c =  r  -> consume_update rr cc (c::acc)
  | (r::_ ), (c::_ ) when c <> r  -> [], read_l
  | _    , []                 -> List.rev acc                      , read_l
  | []   , _                  -> List.append (List.rev acc) code_l , read_l
  | _ -> failwith "No way!"

let rec matches read_l code_l =
  match consume_update read_l code_l [] with
  | [] , _  -> false
  | _  , [] -> true
  | cl , rl -> matches rl cl

let cost barcode =
  let read_l = String.to_seq barcode |> List.of_seq in
  let rec cost_of d =
    if matches read_l (List.take d read_l) then d else cost_of (succ d) in cost_of 1

let () =
  let lines = In_channel.with_open_text "data/dec04.txt" In_channel.input_lines in
  Printf.printf "%d\n" (String.concat "" lines |> cost)
