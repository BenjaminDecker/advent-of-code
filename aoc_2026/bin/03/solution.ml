open Aoc_2026.Utils

type pos = Tree | Ground

let pos_of_char = function '#' -> Tree | '.' -> Ground | _ -> raise (Failure "Uff")
let remove_second l = (l |> List.hd) :: (l |> List.tl |> List.tl)
let truncate_lines l = l |> remove_second |> List.map remove_second

let rec count_here lines =
  match lines with
  | [] -> 0 (* No lines at all, should not happen I think *)
  | _ :: [] -> 0 (* Only one line left *)
  | (_ :: []) :: _ -> 0 (* Only one column left *)
  | (Tree :: Tree :: _) :: (Tree :: Tree :: _) :: _ -> 1 + count_here (truncate_lines lines)
  | _ -> count_here (truncate_lines lines)

let rec count_all_rectangles lines =
  let rec iterate_rows = function [] -> 0 | lines -> count_here lines + iterate_rows (lines |> List.tl) in
  match lines with
  | [] -> 0
  | [] :: _ -> 0
  | lines -> iterate_rows lines + count_all_rectangles (lines |> List.map List.tl)

let sol01 lines =
  lines |> List.map String.to_seq |> List.map (Seq.map pos_of_char) |> List.map List.of_seq |> count_all_rectangles

let () =
  Printexc.record_backtrace true;
  let lines = read_lines "bin/03/input.txt" in
  print_endline "Solution 1:";
  sol01 lines |> print_int |> print_newline
(* print_endline "Solution 2:";
  sol02 lines |> print_int |> print_newline *)
