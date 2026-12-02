open Aoc_2026.Utils

let color_value = function
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> raise (Failure "Uff")

let step_length pos next =
  let step = Int.erem (next - pos) 6 in if step = 0 then 6 else step

let rec step_sizes pos = function
  | [] -> []
  | next::rest -> (step_length pos next)::(step_sizes next rest)

let sol01 lines =
  lines |> List.hd |> String.to_seq |> Seq.map color_value |> List.of_seq |> step_sizes 0 |> List.fold_left (+) 0

let () =
  Printexc.record_backtrace true;
  let lines = read_lines "bin/02/input.txt" in
  print_endline "Solution 1:";
  sol01 lines |> print_int |> print_newline;
  (* print_endline "Solution 2:";
  sol02 lines |> print_int |> print_newline *)
