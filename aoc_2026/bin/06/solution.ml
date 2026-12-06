open Aoc_2026.Utils

let parse_line line =
  let split = String.split_on_char '-' line in
  let n1 = split |> List.hd |> int_of_string in
  let n_list = split |> List.tl |> List.hd |> String.split_on_char ',' |> List.map int_of_string in
  n_list |> List.fold_left (fun connections n -> (n1, n) :: (n, n1) :: connections) []

let insert_new_connection h n1 n2 =
  match Hashtbl.find_opt h n1 with
  | None ->
      Hashtbl.add h n1 [ n2 ];
      h
  | Some l ->
      Hashtbl.replace h n1 (n2 :: l);
      h

let collect_connections lines =
  lines |> List.map parse_line |> List.flatten
  |> List.fold_left (fun h (n1, n2) -> insert_new_connection h n1 n2) (Hashtbl.create 0)

module IntSet = Set.Make (Int)

let remove_border h =
  let border =
    h |> Hashtbl.to_seq |> Seq.filter (fun (_, n_list) -> List.length n_list < 4) |> Seq.map fst |> IntSet.of_seq
  in
  h
  |> Hashtbl.filter_map_inplace (fun n1 n_list ->
      if IntSet.mem n1 border then None else Some (n_list |> List.filter (fun e -> not (IntSet.mem e border))));
  h

let rec remove_layers h =
  let keys = h |> Hashtbl.to_seq_keys in
  if keys |> Seq.length = 1 then keys |> Seq.uncons |> Option.get |> fst else remove_layers (remove_border h)

let sol01 lines =
  let h = lines |> collect_connections in
  remove_layers h

let () =
  Printexc.record_backtrace true;
  let lines = read_lines "bin/06/input.txt" in
  print_endline "Solution 1:";
  sol01 lines |> print_int |> print_newline
