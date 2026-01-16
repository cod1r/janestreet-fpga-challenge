open Base
open Hardcaml

let input =
  {|
    L68
    L30
    R48
    L5
    R60
    L55
    L1
    L99
    R14
    L82

|}
  |> String.strip ~drop:(fun c -> Char.is_whitespace c)
  |> fun s ->
  String.split s ~on:'\n'
  |> fun l ->
  List.map l ~f:(fun s -> String.strip ~drop:(fun c -> Char.is_whitespace c) s)
;;

module Data = struct
  type 'a t =
    { dir : 'a [@bits 1]
    ; n : 'a [@bits 32]
    }
  [@@deriving hardcaml]
end

module I = struct
  type 'a t =
    { data : 'a Data.t
    ; start : 'a
    ; clock : 'a
    ; size : 'a [@bits 32]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { ans : 'a [@bits 32]
    ; done_ : 'a
    ; index : 'a [@bits 32]
    ; data_n : 'a [@bits 32]
    ; value : 'a [@bits 32]
    }
  [@@deriving hardcaml]
end

module State = struct
  type t =
    | Start
    | Calculate
    | Set_N
  [@@deriving sexp_of, compare ~localize, enumerate]
end

let create _scope (i : _ I.t) : _ O.t =
  let spec = Reg_spec.create ~clock:i.clock () in
  let sm = Always.State_machine.create (module State) spec in
  let ans = Always.Variable.reg spec ~width:32 in
  let value = Always.Variable.reg spec ~width:32 in
  let done_ = Always.Variable.reg spec ~width:1 in
  let index = Always.Variable.reg spec ~width:32 in
  let n = Always.Variable.reg spec ~width:32 in
  Always.(
    compile
      [ sm.switch
          [ ( Start
            , [ index <--. 0
              ; done_ <--. 0
              ; value <--. 50
              ; ans <--. 0
              ; when_ i.start [ sm.set_next Set_N ]
              ] )
          ; ( Calculate
            , Signal.
                [ if_
                    (n.value <=+. 100)
                    [ if_
                        (i.data.dir ==:. 1)
                        [ if_
                            (value.value +: n.value >+. 99)
                            [ value <-- value.value +: n.value -:. 100 ]
                            [ value <-- value.value +: n.value ]
                        ]
                        [ if_
                            (value.value -: n.value <+. 0)
                            [ value <-- value.value -: n.value +:. 100 ]
                            [ value <-- value.value -: n.value ]
                        ]
                    ; if_ (value.value ==:. 0) [ ans <-- ans.value +:. 1 ] []
                    ; if_ (index.value ==: i.size) [ done_ <--. 1 ] []
                    ; index <-- index.value +:. 1
                    ; sm.set_next Set_N
                    ]
                    [ n <-- n.value -:. 100 ]
                ] )
          ; Set_N, [ n <-- i.data.n; sm.set_next Calculate ]
          ]
      ]);
  { ans = ans.value
  ; done_ = done_.value
  ; index = index.value
  ; data_n = i.data.n
  ; value = value.value
  }
;;

let create_part2 _scope (i : _ I.t) : _ O.t =
  let spec = Reg_spec.create ~clock:i.clock () in
  let sm = Always.State_machine.create (module State) spec in
  let ans = Always.Variable.reg spec ~width:32 in
  let value = Always.Variable.reg spec ~width:32 in
  let done_ = Always.Variable.reg spec ~width:1 in
  let index = Always.Variable.reg spec ~width:32 in
  let n = Always.Variable.reg spec ~width:32 in
  Always.(
    compile
      [ sm.switch
          [ ( Start
            , [ index <--. 0
              ; done_ <--. 0
              ; value <--. 50
              ; ans <--. 0
              ; when_ i.start [ sm.set_next Set_N ]
              ] )
          ; ( Calculate
            , Signal.
                [ if_
                    (n.value <+. 100)
                    [ if_
                        (i.data.dir ==:. 1)
                        [ if_
                            (value.value +: n.value >+. 99)
                            [ value <-- value.value +: n.value -:. 100 ]
                            [ value <-- value.value +: n.value ]
                        ; if_
                            (value.value +: n.value >=+. 100)
                            [ ans <-- ans.value +:. 1 ]
                            []
                        ]
                        [ if_
                            (value.value -: n.value <+. 0)
                            [ value <-- value.value -: n.value +:. 100 ]
                            [ value <-- value.value -: n.value ]
                        ; if_
                            (value.value -: n.value
                             ==:. 0
                             |: (value.value >+. 0 &: (value.value -: n.value <+. 0)))
                            [ ans <-- ans.value +:. 1 ]
                            []
                        ]
                    ; if_ (index.value ==: i.size) [ done_ <--. 1 ] []
                    ; index <-- index.value +:. 1
                    ; sm.set_next Set_N
                    ]
                    [ n <-- n.value -:. 100; ans <-- ans.value +:. 1 ]
                ] )
          ; Set_N, [ n <-- i.data.n; sm.set_next Calculate ]
          ]
      ]);
  { ans = ans.value
  ; done_ = done_.value
  ; index = index.value
  ; data_n = i.data.n
  ; value = value.value
  }
;;

type part =
  | Part1
  | Part2

module Memory = struct
  module I = struct
    type 'a t =
      { clock : 'a
      ; write_address : 'a [@bits 32]
      ; write_data : 'a Data.t
      ; write_enable : 'a
      ; start : 'a
      ; size : 'a [@bits 32]
      }
    [@@deriving hardcaml]
  end

  let create
        scope
        part
        ({ clock; write_address; write_data; write_enable; size; start } : _ I.t)
    : _ O.t
    =
    let read_address = Signal.(wire 32 -- "read_address") in
    let read_output =
      Signal.multiport_memory
        (Int.pow 2 (Signal.width read_address))
        ~write_ports:
          [| { write_address
             ; write_data = Data.Of_signal.pack write_data
             ; write_clock = clock
             ; write_enable
             }
          |]
        ~read_addresses:[| read_address |]
      |> fun a -> Signal.output "output" a.(0)
    in
    let create = if phys_equal part Part1 then create else create_part2 in
    let output =
      create scope { data = Data.Of_signal.unpack read_output; clock; start; size }
    in
    Signal.assign read_address output.index;
    output
  ;;
end

module Testbench = struct
  module Sim = Cyclesim.With_interface (Memory.I) (O)

  let run_part part =
    let scope =
      Scope.create ~auto_label_hierarchical_ports:true ~flatten_design:true ()
    in
    let sim = Sim.create (Memory.create scope part) in
    let inputs = Cyclesim.inputs sim in
    let outputs = Cyclesim.outputs sim in
    let load_inputs ~input_list =
      inputs.write_enable := Bits.of_int ~width:1 1;
      List.iteri input_list ~f:(fun i d ->
        inputs.write_address := Bits.of_int ~width:32 i;
        inputs.write_data.dir := d.Data.dir;
        inputs.write_data.n := d.n;
        Cyclesim.cycle sim);
      inputs.size := Bits.of_int ~width:32 (List.length input_list);
      inputs.write_enable := Bits.of_int ~width:1 0
    in
    let input_list =
      List.map input ~f:(fun s ->
        let first_char = s.[0] in
        let number = String.sub ~pos:1 ~len:(String.length s - 1) s |> Int.of_string in
        Data.
          { dir =
              (match first_char with
               | 'L' -> Bits.of_int ~width:1 0
               | 'R' -> Bits.of_int ~width:1 1
               | _ -> failwith "impossible")
          ; n = Bits.of_int ~width:32 number
          })
    in
    let run () =
      load_inputs ~input_list;
      inputs.start := Bits.of_int ~width:1 1;
      while Bits.to_int !(outputs.done_) = 0 do
        Cyclesim.cycle sim
      done
    in
    run ();
    Bits.to_int !(outputs.ans)
  ;;

  let run () =
    assert (run_part Part1 = 3);
    assert (run_part Part2 = 6)
  ;;
end
