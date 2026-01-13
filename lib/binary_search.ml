open Hardcaml

let write_clock = Signal.input "clock" 1
let address = Signal.input "address" 8
let write_enable = Signal.input "enable" 1
let data = Signal.input "data" 32
let spec = Reg_spec.create ~clock:write_clock ()

let read_address =
  Signal.multiport_memory
    (1 lsl 8)
    ~write_ports:
      [| { write_clock
         ; write_enable
         ; write_data = data
         ; write_address = address
         }
      |]
    ~read_addresses:[| address |]
  |> fun a -> a.(0)
;;

let wire_output = Signal.(wireof read_address -- "wire_output")
let circuit = Circuit.create_exn ~name:"circuit" [ wire_output ]
let sim = Cyclesim.create circuit
let data_ref = Cyclesim.in_port sim "data"
let address_ref = Cyclesim.in_port sim "address"
let write_enable_ref = Cyclesim.in_port sim "enable"
let output = Cyclesim.out_port sim "wire_output"

let () = data_ref := Bits.of_int ~width:32 69420
let () = write_enable_ref := Bits.of_int ~width:1 1
let () = Cyclesim.cycle sim
let () = write_enable_ref := Bits.of_int ~width:1 0
let () = address_ref := Bits.of_int ~width:8 69420
let () = Cyclesim.cycle sim

let print_read_address () =
  Printf.printf "%d\n" (Bits.to_int !output);
  flush_all ()
;;

let print_rtl () =
  Rtl.print Vhdl circuit
