open Aoc_2025.Utils

let sol01 lines = lines |> List.length
let sol02 lines = lines |> List.length

let () =
  Printexc.record_backtrace true;
  let lines = read_lines "bin/12/input.txt" in
  print_endline "Solution 1:";
  sol01 lines |> print_int |> print_newline;
  print_endline "Solution 2:";
  sol02 lines |> print_int |> print_newline
