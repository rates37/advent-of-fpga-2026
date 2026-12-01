open! Core
open Hardcaml
open Harness

let%expect_test "64 bit values to decimal" =
  let digits, busy =
    Aof.Bcd.create (domain ()) ~start:(Signal.input "start" 1)
      ~value:(Signal.input "value" 64)
  in
  let sim =
    sim
      (("busy", busy) :: List.mapi digits ~f:(fun i d -> (sprintf "d%02d" i, d)))
  in
  reset sim;

  let convert v =
    set sim "value" (Bits.of_int64 ~width:64 v);
    set sim "start" Bits.vdd;
    Cyclesim.cycle sim;
    set sim "start" Bits.gnd;
    let cycles = ref 0 in
    while Bits.to_bool !(Cyclesim.out_port sim "busy") do
      Cyclesim.cycle sim;
      incr cycles
    done;
    let s =
      List.rev_map
        (List.range 0 (List.length digits))
        ~f:(fun i ->
          Int.to_string
            (Bits.to_int !(Cyclesim.out_port sim (sprintf "d%02d" i))))
      |> String.concat
    in
    printf "%s %s (%d cycles)\n" (sprintf "%Lu" v) s !cycles
  in
  List.iter ~f:convert
    [ 0L; 1L; 9L; 10L; 69L; 420L; 4294967296L; -1L; -12345678L ];

  [%expect
    {|
    0 00000000000000000000 (64 cycles)
    1 00000000000000000001 (64 cycles)
    9 00000000000000000009 (64 cycles)
    10 00000000000000000010 (64 cycles)
    69 00000000000000000069 (64 cycles)
    420 00000000000000000420 (64 cycles)
    4294967296 00000000004294967296 (64 cycles)
    18446744073709551615 18446744073709551615 (64 cycles)
    18446744073697205938 18446744073697205938 (64 cycles)
    |}]
