let rec consume_update read_seq code_seq acc = match read_seq (), code_seq () with
  | Seq.Cons (r, rr), Seq.Cons (c, cc) when c = '?' -> consume_update rr cc (r::acc)
  | Seq.Cons (r, rr), Seq.Cons (c, cc) when r = '?' -> consume_update rr cc (c::acc)
  | Seq.Cons (r, rr), Seq.Cons (c, cc) when c =  r  -> consume_update rr cc (c::acc)
  | Seq.Cons (r, _ ), Seq.Cons (c, _ ) when c <> r  -> Seq.empty, read_seq
  | _          , Seq.Nil ->             List.rev acc |> List.to_seq           , read_seq
  | Seq.Nil    , _       -> Seq.append (List.rev acc |> List.to_seq) code_seq , read_seq
  | _ -> failwith "No way!"

let rec matches read_seq code_seq =
  match consume_update read_seq code_seq [] with
  | code_seq' ,        _  when Seq.is_empty code_seq' -> false
  | _         , read_seq' when Seq.is_empty read_seq' -> true
  | code_seq' , read_seq' -> matches read_seq' code_seq'

let cost barcode =
  let read_seq = String.to_seq barcode in
  let rec cost_of d =
    if matches read_seq (Seq.take d read_seq) then d else cost_of (succ d) in cost_of 1

let () =
  let lines = In_channel.with_open_text "data/dec04.txt" In_channel.input_lines in
  Printf.printf "%d\n" (String.concat "" lines |> cost)
