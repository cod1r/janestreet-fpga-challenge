open Hardcaml

let create () =
  let write_clock = Signal.input "clock" 1
  and address = Signal.input "address" 8
  and write_enable = Signal.input "enable" 1
  and data = Signal.input "data" 32 in
  let read_address =
    Signal.multiport_memory
      (1 lsl Signal.width address)
      ~write_ports:
        [| { write_clock; write_enable; write_data = data; write_address = address } |]
      ~read_addresses:[| address |]
    |> fun a -> a.(0)
  in
  Signal.output "read_address" read_address
;;

let read_address_output = create ()
let circuit = Circuit.create_exn ~name:"circuit" [ read_address_output ]
let sim = Cyclesim.create circuit
let data_ref = Cyclesim.in_port sim "data"
let address_ref = Cyclesim.in_port sim "address"
let write_enable_ref = Cyclesim.in_port sim "enable"
let output = Cyclesim.out_port sim "read_address"
let print_rtl () = Rtl.print Vhdl circuit

let load_input ~input_arr ~sim =
  write_enable_ref := Bits.of_int ~width:(Bits.width !write_enable_ref) 1;
  Array.iteri
    (fun i n ->
       data_ref := Bits.of_int ~width:(Bits.width !data_ref) n;
       address_ref := Bits.of_int ~width:(Bits.width !address_ref) i;
       Cyclesim.cycle sim)
    input_arr;
  write_enable_ref := Bits.of_int ~width:(Bits.width !write_enable_ref) 0
;;

let print_memory ~size =
  for i = 0 to size - 1 do
    address_ref := Bits.of_int ~width:(Bits.width !address_ref) i;
    Cyclesim.cycle sim;
    Printf.printf "%d " (Bits.to_int !output)
  done;
  print_newline ();
  flush_all ()
;;

let input_arr = [| 1; 2; 3; 4; 5 |]
let () = load_input ~input_arr ~sim
