open Janestreet_fpga_challenge

let found = Binary_search.binary_search ()
let () = if found then print_endline "FOUND" else print_endline "NOT FOUND"
let () = Binary_search.print_waves ()
