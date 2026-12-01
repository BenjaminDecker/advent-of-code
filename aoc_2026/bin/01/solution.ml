open Aoc_2026.Utils

let count_occurances numbers =
  let numbers = numbers |> List.sort compare in
  let acc = [(List.hd numbers, 1)] in
  List.fold_left
    (
      fun acc elem -> let (v, n) = List.hd acc in
      if v = elem then (v, n + 1) :: List.tl acc else (elem, 1) :: acc
    )
    acc
    numbers

let occurances lines = lines |> List.map int_of_string |> List.sort compare |> count_occurances |> List.sort (fun (_, a) (_, b) -> compare b a)

let sol01 lines = let occ = occurances lines in
  fst (List.nth occ 0) * fst (List.nth occ 1) * fst (List.nth occ 2)

let sol02 lines = let occ = List.rev (occurances lines) in
  fst (List.nth occ 0) * fst (List.nth occ 1) * fst (List.nth occ 2)

let () =
  Printexc.record_backtrace true;
  let lines = read_lines "bin/01/input.txt" in
  print_endline "Solution 1:";
  sol01 lines |> print_int |> print_newline;
  (* print_endline "Solution 2:"; *)
  sol02 lines |> print_int |> print_newline
