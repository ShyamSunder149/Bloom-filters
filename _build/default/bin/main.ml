let read_file filename =
  let lines = ref [] in
  let chan = open_in filename in
    try
      while true; do
        lines := input_line chan :: !lines
      done; !lines
        with End_of_file ->
          close_in chan;
     List.rev !lines;;

let lines = ref (read_file "./sec/input.txt")
let bit_array_size = ref 0;;
let () =
  let n = List.length !lines in
  bit_array_size := int_of_float (-. (float_of_int n  *. Float.log 0.05) /. (Float.pow (Float.log 2.0) 2.0))
;;

let stable_hash s =
  let md5 = Digest.string s in
  int_of_string("0x" ^ String.sub (Digest.to_hex md5) 0 8) mod !bit_array_size
;;

let bit_array = Array.make !bit_array_size false
let insert_statement v =
  lines := !lines @ [v];
  let h = stable_hash v in
  bit_array.(h) <- true;
  print_endline "";
  ()
;;

let () =
  List.iter insert_statement !lines
;;

let check k =
  let h = stable_hash k in
  if bit_array.(h) then Printf.printf "Word %s is present\n" k
  else print_endline "Word is not present"

let handle_input k v = match k with
  |   "exit" -> exit 0
  |   "insert" -> insert_statement v
  |   "check" -> check v
  |   _ -> print_endline "invalid command"
;;

let () = print_endline "Bloom filters";;
while true; do
  print_string "> ";
  let s = read_line () in
  let ls = String.split_on_char ' ' s in
  match ls with
  | [k; v] -> handle_input k v
  | [k] -> handle_input k ""
  | _ -> print_endline "Invalid input"
done
