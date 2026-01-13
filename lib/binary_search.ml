open Hardcaml
open Hardcaml_waveterm

let create () =
  let write_clock = Signal.input "clock" 1
  and address = Signal.input "address" 8
  and write_enable = Signal.input "enable" 1
  and data = Signal.input "data" 32
  and start_finding = Signal.input "start_finding" 1
  and memory_size = Signal.input "memory_size" 8 in
  let wire_left = Signal.(wire 8 -- "wire_left") in
  let wire_right = Signal.(wire 8 -- "wire_right") in
  let spec = Reg_spec.create ~clock:write_clock () in
  let mid = Signal.reg spec Signal.(wire_left +: srl (wire_right -: wire_left) 1) in
  let read_addresses =
    Signal.multiport_memory
      (1 lsl Signal.width address)
      ~write_ports:
        [| { write_clock; write_enable; write_data = data; write_address = address } |]
      ~read_addresses:[| address; mid |]
  in
  let mid_value = read_addresses.(1) in
  let looking_for = Signal.input "looking_for" 32 in
  let invalid =
    Signal.reg
      spec
      Signal.(
        wire_left
        ==: wire_right
        &: (mid_value <>: looking_for)
        &: (mid ==: wire_left +: srl (wire_right -: wire_left) 1))
  in
  let found =
    Signal.reg
      spec
      Signal.(
        mux
          (looking_for ==: mid_value &: (start_finding ==:. 1) &: (invalid ==:. 0))
          [ Signal.of_int ~width:1 0; Signal.of_int ~width:1 1 ])
  in
  let left =
    Signal.reg
      spec
      Signal.(
        mux
          (start_finding ==:. 1)
          [ of_int ~width:8 0; mux (mid_value <: looking_for) [ wire_left; mid +:. 1 ] ])
  and right =
    Signal.reg
      spec
      Signal.(
        mux
          (start_finding ==:. 1)
          [ memory_size -:. 1; mux (mid_value >: looking_for) [ wire_right; mid ] ])
  in
  Signal.assign wire_left left;
  Signal.assign wire_right right;
  [ Signal.output "read_address" read_addresses.(0)
  ; Signal.output "invalid" invalid
  ; Signal.output "found" found
  ; Signal.output "mid_value" mid_value
  ; Signal.output "right" right
  ; Signal.output "left" left
  ; Signal.output "mid" mid
  ]
;;

let output_list = create ()
let circuit = Circuit.create_exn ~name:"circuit" output_list
let sim = Cyclesim.create circuit
let waves, sim = Waveform.create sim
let data_ref = Cyclesim.in_port sim "data"
let address_ref = Cyclesim.in_port sim "address"
let write_enable_ref = Cyclesim.in_port sim "enable"
let start_finding_ref = Cyclesim.in_port sim "start_finding"
let memory_size_ref = Cyclesim.in_port sim "memory_size"
let looking_for_ref = Cyclesim.in_port sim "looking_for"
let output = Cyclesim.out_port sim "read_address"
let found = Cyclesim.out_port sim "found"
let invalid = Cyclesim.out_port sim "invalid"
let mid_value = Cyclesim.out_port sim "mid_value"
let left = Cyclesim.out_port sim "left"
let right = Cyclesim.out_port sim "right"
let mid = Cyclesim.out_port sim "mid"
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

let binary_search () =
  load_input ~input_arr ~sim;
  memory_size_ref := Bits.of_int ~width:8 (Array.length input_arr);
  looking_for_ref := Bits.of_int ~width:32 0;
  Cyclesim.cycle sim;
  print_memory ~size:(Array.length input_arr);
  start_finding_ref := Bits.of_int ~width:1 1;
  while Bits.to_int !invalid = 0 && Bits.to_int !found = 0 do
    Cyclesim.cycle sim
  done;
  Bits.to_int !found = 1
;;

let print_waves () =
  Waveform.print waves
