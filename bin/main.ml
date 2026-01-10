open Hardcaml
open Janestreet_fpga_challenge

let print_output output =
  Printf.printf "%d\n" (Bits.to_int output);
  flush_all ()
;;

let clock = Signal.input "clock" 1
let spec = Reg_spec.create ~clock ()
let wire' = Signal.wire 2
let wire' = Signal.(wire' -- "test")
let register = Signal.reg spec Signal.(wire' +:. 1)
let () = Signal.assign wire' register
let circuit = Circuit.create_exn ~name:"circuit" [ wire' ]
let sim = Cyclesim.create circuit
let output = Cyclesim.out_port sim "test"
let () = Cyclesim.cycle sim
let () = print_output !output
let () = Cyclesim.cycle sim
let () = print_output !output
let () = Cyclesim.cycle sim
let () = print_output !output
let () = Cyclesim.cycle sim
let () = print_output !output
let () = Fib.run ()
let () = Fib.run ()
let () = Fib.run ()
let () = Fib.run ()
let () = Fib.run ()
let () = Fib.run ()
let () = Fib.run ()
let () = Fib.run ()
let () = Fib.print_rtl ()
