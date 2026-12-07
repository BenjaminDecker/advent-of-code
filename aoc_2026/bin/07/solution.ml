open Aoc_2026.Utils

type instruction = Known of (int * int) | Relative of (string * (int * int)) | Between of (string * string)

let parse_coordinate s =
  let split = s |> String.split_on_char ',' in
  (int_of_string (List.nth split 0), int_of_string (List.nth split 1))

let parse_instruction line =
  let split = line |> String.split_on_char ' ' in
  let id = split |> List.hd in
  let rest = List.nth split 2 in
  let instr =
    match rest with
    | "at" -> Known (parse_coordinate (List.nth split 3))
    | "between" -> Between (List.nth split 3, List.nth split 5)
    | _ -> Relative (List.nth split 4, parse_coordinate (List.nth split 2))
  in
  (id, instr)

let parse_instructions lines = lines |> List.map parse_instruction
let add_coords (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)
let negate_coord (x, y) = (-x, -y)
let sub_coords c1 c2 = add_coords c1 (negate_coord c2)
let div_coords (x, y) d = (x / d, y / d)
let string_of_coords (x, y) = string_of_int x ^ "," ^ string_of_int y

let map_assoc known_locations_assoc assoc =
  match assoc with
  | _, Known _ -> None
  | l1, Relative (l2, relative_c) -> (
      match (List.assoc_opt l1 known_locations_assoc, List.assoc_opt l2 known_locations_assoc) with
      | Some _, Some _ -> None
      | Some c1, None -> Some (l2, Known (sub_coords c1 relative_c))
      | None, Some c2 -> Some (l1, Known (add_coords c2 relative_c))
      | _ -> Some assoc)
  | l2, Between (l1, l3) -> (
      match
        ( List.assoc_opt l2 known_locations_assoc,
          List.assoc_opt l1 known_locations_assoc,
          List.assoc_opt l3 known_locations_assoc )
      with
      | Some _, Some _, Some _ -> None
      | Some c2, Some c1, None -> Some (l3, Known (add_coords c2 (sub_coords c2 c1)))
      | Some c2, None, Some c3 -> Some (l1, Known (add_coords c2 (sub_coords c2 c3)))
      | None, Some c1, Some c3 -> Some (l2, Known (add_coords c1 (div_coords (sub_coords c3 c1) 2)))
      | _ -> Some assoc)

let solve lines =
  let rec imp known_coords_assoc remain_instr_assoc =
    match remain_instr_assoc |> List.partition_map (function label, Known c -> Left (label, c) | e -> Right e) with
    | [], _ -> known_coords_assoc
    | new_known_coords_assoc, remain_instr_assoc ->
        let new_known_coords_assoc = List.append new_known_coords_assoc known_coords_assoc in
        let remain_instr_assoc =
          remain_instr_assoc
          |> List.map (map_assoc new_known_coords_assoc)
          |> List.filter Option.is_some |> List.map Option.get
        in
        imp new_known_coords_assoc remain_instr_assoc
  in
  imp [] (lines |> parse_instructions)

let sol01 lines = lines |> solve |> List.assoc "SHOVEL"
(* let sol02 lines = lines |> solve |> List.assoc "X" *)

let () =
  Printexc.record_backtrace true;
  let lines = read_lines "bin/07/input.txt" in
  print_endline "Solution 1:";
  sol01 lines |> string_of_coords |> print_endline
(* print_endline "Solution 2:"; *)
(* sol02 lines |> string_of_coords |> print_endline *)
