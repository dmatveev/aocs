let top_update = function
  | ((ia, a), (ib, b), (_ , c)), (ix, x) when x > c && ix <> ia && ix <> ib -> ((ia, a), (ib, b), (ix, x))
  | ((ia, a), (_ , b), (ic, c)), (ix, x) when x > b && ix <> ia && ix <> ic -> ((ia, a), (ix, x), (ic, c))
  | ((_ , a), (ib, b), (ic, c)), (ix, x) when x > a && ix <> ib && ix <> ic -> ((ix, x), (ib, b), (ic, c))
  | t, _ -> t

let rec read_update tbl top file =
  match In_channel.input_line file with
  | Some line -> let id = int_of_string line in
                 let oc = Option.value (Hashtbl.find_opt tbl id) ~default: 0 in
                 let nc = oc + 1 in
                 Hashtbl.replace tbl id nc;
                 top := top_update (!top, (id, nc));
                 read_update tbl top file
  | None -> tbl

let () =
  let top = ref ((0, 0), (0, 0), (0, 0)) in
  let _ = In_channel.with_open_text "data/dec01.txt" (read_update (Hashtbl.create 512) top) in
  let ((it1, i1), (it2, i2), (it3, i3)) = !top in
  Printf.printf "%d\n" (it1 * it2 * it3)
