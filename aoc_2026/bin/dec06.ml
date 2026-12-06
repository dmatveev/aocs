let break str =
  let rec impl seq acc = match seq () with
    | Seq.Cons (s, ss) -> if s = '-' || s = ','
                          then Seq.cons acc (impl ss 0)
                          else impl ss (acc * 10 + int_of_char s - 48)
    | Seq.Nil -> Seq.return acc
  in impl (String.to_seq str) 0 |> List.of_seq

let edge m f t =
  let edges = Option.value (Hashtbl.find_opt m f) ~default: [] in
  Hashtbl.replace m f (t::edges)

let insert m str = match break str with
  | (from::tos) -> List.iter (fun t -> edge m from t; edge m t from) tos
  | _ -> failwith "Oops"

let is_corner = function | _::_::[] -> true
                         | _        -> false

let corners tbl =
  Hashtbl.to_seq tbl |> Seq.filter (fun (_, es) -> is_corner es) |> Seq.map fst |> List.of_seq

let solve tbl =
  let max_id = Hashtbl.to_seq_keys tbl |> Seq.fold_left max 0 in
  let mem = Array.make (succ max_id) 0 in
  let top = ref (0, 0) in
  let edges x = Hashtbl.find tbl x in
  let upd d n = let (m, _) = !top in if d > m then top := (d, n) else () in
  let step d n =
    if mem.(n) > 0 then None else (mem.(n) <- d; upd d n; Some n) in
  let mark q =
    let d = succ mem.(q) in
    List.map (step d) (edges q) |> List.filter Option.is_some |> List.map Option.get in
  let rec impl qq = match qq with
    | [] -> ()
    | _  -> List.map mark qq |> List.concat |> impl in
  let start = corners tbl in
  List.iter (fun x -> mem.(x) <- 1) start;
  impl start;
  !top |> snd

let () =
  let lines = In_channel.with_open_text "data/dec06.txt" In_channel.input_lines in
  let tbl = Hashtbl.create 2048 in
  List.iter (insert tbl) lines;
  Printf.printf "%d\n" (solve tbl)

