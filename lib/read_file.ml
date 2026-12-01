let read_day day part =
  let open Core in
  let path = Printf.sprintf "files/%s/%s.txt" day part in
  In_channel.read_lines path
;;
