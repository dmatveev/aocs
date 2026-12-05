let rec matches read_seq code_seq = match read_seq (), code_seq () with
  | Seq.Cons (r, rr), Seq.Cons (c, cc) when r = c || r = '?' -> matches rr cc
  | Seq.Nil, _ -> true
  | _ -> false

let encodes text s = matches (String.to_seq text) (String.to_seq s |> Seq.cycle)

let of_char = String.make 1

let append c codes = match codes with
  | [] -> [of_char c]
  | cc -> List.map (fun s -> s ^ of_char c) cc

let explode xs codes = match codes with
  | [] -> List.map of_char xs
  | cc -> Seq.product (List.to_seq cc) (List.to_seq xs)
          |> Seq.map (fun (pp, p) -> pp ^ of_char p)
          |> List.of_seq

let gen r codes = match r with
  | '?' -> explode ['r';'o';'y';'g';'b';'v'] codes
  |  r  -> append r codes

let cost barcode =
  let rec calc read_seq codes c = match read_seq () with
    | Seq.Cons (r, rs) ->
       let codes' = gen r codes in
       if List.exists (encodes barcode) codes' then c else calc rs codes' (succ c)
    | _ -> failwith "No match?" in
  calc (String.to_seq barcode) [] 1

let () =
  let lines = In_channel.with_open_text "data/dec04.txt" In_channel.input_lines in
  Printf.printf "%d\n" (List.fold_left (fun acc b -> acc + cost b) 0 lines)
