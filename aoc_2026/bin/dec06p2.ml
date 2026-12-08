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

let is_side = function | _::_::_::[] -> true
                       | _           -> false

let corners tbl =
  Hashtbl.to_seq tbl |> Seq.filter (fun (_, es) -> is_corner es) |> Seq.map fst |> List.of_seq

let walk_side tbl mem start =
  mem.(start) <- Some (0, 0);
  let edges x = Hashtbl.find tbl x in
  let unmarked x = Option.is_none (mem.(x)) in
  let[@warning "-partial-match"] (s1::s2::[]) = edges start in
  let rec walk s c = mem.(s) <- Some (0, c);
                     match edges s
                           |> List.filter unmarked
                           |> List.partition (fun x -> let ee = edges x in is_side ee || is_corner ee) with
                     | next::[], sib::[] -> sib :: walk next (c + 1)
                     | next::[], []      -> [next]
                     | _ -> failwith "No way" in
  s1 :: walk s2 1

let walk_line tbl mem prev_line i =
  let edges x = Hashtbl.find tbl x in
  let unmarked x = Option.is_none (mem.(x)) in
  let rec walk line c = match line with
    | s::n::nn -> mem.(s) <- Some (i, c);
                  (match edges s |> List.filter (fun x -> unmarked x && x <> n) with
                   | sib::[] -> (Some sib) :: (walk (n::nn) (c + 1))
                   | []      -> None       :: (walk (n::nn) (c + 1))
                   | _       -> failwith "Oops!")
    | x::[] -> mem.(x) <- Some (i, c);
               (match edges x |> List.filter unmarked with
                | sib::[] -> [Some sib]
                | []      -> [None]
                | _       -> failwith "Oops!")
    | _ -> failwith "Oops!" in
  walk prev_line 0

let det (a, b, c, d, e, f, g, h, i) =
  a * (e * i - f * h) - b * (d * i - f * g) + c * (d * h - e * g)

let _solve3 (x1, y1, x2, y2, x3, y3) (x1', x2', x3') =
  let d = det (x1 , y1 , 1,   x2 , y2 , 1  , x3 , y3 , 1  )     in
  let a = det (x1', y1 , 1,   x2', y2 , 1  , x3', y3 , 1  ) / d in
  let b = det (x1 , x1', 1,   x2 , x2', 1  , x3 , x3', 1  ) / d in
  let c = det (x1 , y1 , x1', x2 , y2 , x2', x3 , y3 , x3') / d in
  (a, b, c)

let find_transform (y1, x1) (y2, x2) (y3, x3) =
  let (a, b, c) = _solve3 (x1, y1, x2, y2, x3, y3) (47, 29, 56) in
  let (d, e, f) = _solve3 (x1, y1, x2, y2, x3, y3) (30, 59, 35) in
  (a, b, c, d, e, f)

let project (y, x) (a, b, c, d, e, f) = (a * x + b * y + c, d * x + e * y + f)

let enum_grid tbl mem =
  let first_side = corners tbl |> List.hd |> walk_side tbl mem in
  let rec enum d prev_line =
    let next_line = walk_line tbl mem prev_line d in
    if List.for_all Option.is_none next_line
    then ()
    else enum (d + 1) (List.map Option.get next_line) in
  enum 1 first_side

let p (x, y) = Printf.printf "(%d, %d)\n" x y

let () =
  let lines = In_channel.with_open_text "data/dec06.txt" In_channel.input_lines in
  let tbl = Hashtbl.create 2048 in
  List.iter (insert tbl) lines;
  let mem = Array.make 2048 None in
  enum_grid tbl mem;
  let pos_2026 = mem.(2026) |> Option.get in
  match mem.(1), mem.(2), mem.(3) with
  | Some p1, Some p2, Some p3 -> find_transform p1 p2 p3 |> project pos_2026 |> p
  | _ -> failwith "Failure"
