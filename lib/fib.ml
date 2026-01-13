open Hardcaml

module I = struct
  type 'a t =
    { n : 'a [@bits 16]
    ; clock : 'a
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { result : 'a [@bits 16]
    ; done_ : 'a
    }
  [@@deriving hardcaml]
end

let create (i : _ I.t) : _ O.t =
  let spec = Reg_spec.create ~clock:i.clock () in
  let wiref1 = Signal.(wire 16 -- "wiref1") in
  let wiref0 = Signal.(wire 16 -- "wiref0") in
  let wire_curr_num = Signal.(wire 16 -- "curr_num") in
  let f0 =
    Signal.reg
      spec
      (Signal.mux
         Signal.(wiref0 <>:. 0 &: (wire_curr_num >:. 0))
         [ Signal.of_int ~width:16 1; wiref1 ])
  in
  Signal.assign wiref0 f0;
  let f1 =
    Signal.reg
      spec
      Signal.(
        mux
          Signal.(wiref1 <>:. 0 &: (wire_curr_num >:. 0))
          [ Signal.of_int ~width:16 1; wiref1 +: wiref0 ])
  in
  Signal.assign wiref1 f1;
  let curr_num =
    Signal.reg
      spec
      (Signal.mux
         Signal.(wire_curr_num >:. 0)
         [ Signal.(i.n -:. 1); Signal.(wire_curr_num -:. 1) ])
  in
  Signal.assign wire_curr_num curr_num;
  let done_ = Signal.(wire 1 -- "done") in
  Signal.assign done_ Signal.(wire_curr_num ==:. 0);
  { result = wiref1; done_ }
;;

module Sim = Cyclesim.With_interface (I) (O)

let sim = Sim.create create
let result = Cyclesim.out_port sim "result"
let done' = Cyclesim.out_port sim "done_"
let inputs = Cyclesim.in_ports sim
let () = List.iter (fun (n, _) -> print_endline n) inputs
let n = Cyclesim.in_port sim "n"

let print output =
  Printf.printf "%d\n" (Bits.to_int output);
  flush_all ()
;;

let () = n := Bits.of_int ~width:16 4

let run () =
  print_endline "run:";
  Cyclesim.cycle sim;
  print !result;
  print !done'
;;

module Circuit' = Circuit.With_interface (I) (O)

let print_rtl () = Circuit'.create_exn ~name:"fib_n" create |> Rtl.print Verilog

let run_fib () =
  run ();
  run ();
  run ();
  run ();
  run ();
  run ();
  run ();
  run ();
  print_rtl ()
;;
