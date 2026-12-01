open Aoc_2025.Utils

let parse_point line =
  let line = line |> String.split_on_char ',' |> List.map int_of_string in
  (line |> List.hd, line |> List.tl |> List.hd)

let rectangle_size ((x1, y1), (x2, y2)) =
  (abs (x1 - x2) + 1) * (abs (y1 - y2) + 1)

let largest_area_rectangle points =
  points
  |> Seq.unfold (function
    | [] -> None
    | p1 :: xs ->
        let s =
          xs |> List.to_seq |> Seq.map (fun p2 -> rectangle_size (p1, p2))
        in
        Some (s, xs))
  |> Seq.concat |> Seq.fold_left max 0

let sol01 lines = lines |> List.map parse_point |> largest_area_rectangle

let is_valid points ((x1, y1), (x2, y2)) =
  let small_x, large_x = if x1 < x2 then (x1, x2) else (x2, x1) in
  let small_y, large_y = if y1 < y2 then (y1, y2) else (y2, y1) in
  points
  |> List.exists (fun (x3, y3) ->
      (small_x < x3 && x3 < large_x) && small_y < y3 && y3 < large_y)
  |> not

let sol02 lines =
  let points = lines |> List.map parse_point in
  points |> List.to_seq
  |> (fun points -> Seq.product points points)
  |> Seq.filter (is_valid points)
  |> Seq.map (fun p -> (p, p))
  |> Seq.map (fun (p1, p2) -> (p1, p2 |> rectangle_size))
  |> Seq.fold_left
       (fun ((p11, p12), size1) ((p21, p22), size2) ->
         if size1 > size2 then ((p11, p12), size1) else ((p21, p22), size2))
       (((0, 0), (0, 0)), 0)
  |> fun (((x1, y1), (x2, y2)), size) ->
  string_of_int x1 ^ ", " ^ string_of_int y1 ^ "\t" ^ string_of_int x2 ^ ", "
  ^ string_of_int y2
  |> print_endline;
  size

let () =
  Printexc.record_backtrace true;
  let lines = read_lines "bin/09/test.txt" in
  print_endline "Solution 1:";
  sol01 lines |> print_int |> print_newline;
  print_endline "Solution 2:";
  sol02 lines |> print_int |> print_newline
