open Read_file

type keyValue =
  { key : string
  ; count : int
  }

type order =
  | ASC
  | DESC

let rec find_opt_key_value (keys : keyValue list) foo =
  match keys with
  | [] -> None
  | head :: tail ->
    if String.equal head.key foo then Some head else find_opt_key_value tail foo
;;

let multiply_top_three (keys : keyValue list) (o : order) =
  let ordered_list =
    List.sort
      (match o with
       | DESC -> fun a b -> compare b.count a.count
       | ASC -> fun a b -> compare a.count b.count)
      keys
  in
  let rec multiply counter foo accum =
    match foo with
    | [] -> accum
    | head :: tail ->
      if counter > 2
      then accum
      else (
        let new_accum =
          match accum with
          | 0 -> int_of_string head.key
          | _ -> accum * int_of_string head.key
        in
        multiply (counter + 1) tail new_accum)
  in
  multiply 0 ordered_list 0
;;

let rec day_01_resolver (lines : string list) (keys : keyValue list) =
  match lines with
  | [] -> keys
  | head :: tail ->
    let exists = find_opt_key_value keys head in
    (match exists with
     | None ->
       let new_key = { key = head; count = 1 } in
       let new_list = new_key :: keys in
       day_01_resolver tail new_list
     | Some foo ->
       let filtered_list =
         List.filter (fun key -> not (String.equal key.key foo.key)) keys
       in
       let new_key = { key = foo.key; count = foo.count + 1 } in
       let new_list = new_key :: filtered_list in
       day_01_resolver tail new_list)
;;

let day_01_part_one () =
  let lines = read_day "day01" "part1" in
  let values = day_01_resolver lines [] in
  let top_3_multiplied = multiply_top_three values DESC in
  print_endline @@ Printf.sprintf "Part one answer is '%d'" top_3_multiplied
;;

let day_01_part_two () =
  let lines = read_day "day01" "part1" in
  let values = day_01_resolver lines [] in
  let top_3_multiplied = multiply_top_three values ASC in
  print_endline @@ Printf.sprintf "Part two answer is '%d'" top_3_multiplied
;;
