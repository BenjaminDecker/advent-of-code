open Aoc_2026.Utils

type button = Oct | Bksp | Mul of int | Div of int | Replace of int * int | Append of int

let digit_of_char c = Char.code c - Char.code '0'
let char_of_digit d = Char.chr (Char.code '0' + d)

let button_of_string s =
  match s |> String.to_seq |> List.of_seq with
  | '[' :: 'b' :: _ -> Bksp
  | '[' :: 'o' :: _ -> Oct
  | '[' :: '*' :: n :: _ -> Mul (digit_of_char n)
  | '[' :: '/' :: n :: _ -> Div (digit_of_char n)
  | '[' :: n1 :: '-' :: '>' :: n2 :: _ -> Replace (digit_of_char n1, digit_of_char n2)
  | '[' :: n :: _ -> Append (digit_of_char n)
  | _ -> raise (Failure "uff")

let to_octal n = n |> Printf.sprintf "%o" |> int_of_string

let replace_digits n1 n2 n =
  n |> string_of_int |> String.map (fun c -> if digit_of_char c = n1 then char_of_digit n2 else c) |> int_of_string

let push_button number button =
  let result =
    match button with
    | Oct -> to_octal number
    | Bksp -> number / 10
    | Mul n -> number * n
    | Div n -> number / n
    | Replace (n1, n2) -> replace_digits n1 n2 number
    | Append n -> (number * 10) + n
  in
  if result > 9999 then 0 else result

module IntSet = Set.Make (Int)

let push_all_buttons number buttons = buttons |> List.map (push_button number) |> IntSet.of_list

let push_everything numbers buttons =
  numbers |> IntSet.fold (fun number new_numbers -> push_all_buttons number buttons |> IntSet.union new_numbers) numbers

let rec push_alot depth max_depth numbers buttons =
  if depth = max_depth then numbers
  else
    let result = push_everything numbers buttons in
    if IntSet.cardinal numbers = IntSet.cardinal result then result
    else result |> IntSet.union (push_alot (depth + 1) max_depth result buttons)

let solve depth lines =
  lines |> List.hd |> String.split_on_char ' ' |> List.map button_of_string |> push_alot 0 depth (IntSet.singleton 0)
  |> fun numbers -> IntSet.fold ( + ) numbers 0

let sol01 = solve 3
let sol02 = solve (-1)

let () =
  Printexc.record_backtrace true;
  let lines = read_lines "bin/05/input.txt" in
  print_endline "Solution 1:";
  sol01 lines |> print_int |> print_newline;
  print_endline "Solution 2:";
  sol02 lines |> print_int |> print_newline
