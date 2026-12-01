open! Core
open Hardcaml
open Harness
module Input_stream = Aof.Input_stream.Make (Device)

(* Takes a bytes with [ready] high on a random ~[ready_pct]% of cycles. 
   Checks the stream invariants along the way. *)
let run ?(ready_pct = 50) input =
  let rng = Random.State.make [| String.length input |] in
  let ready = Signal.input "ready" 1 in
  let s = Input_stream.create (scope ()) (domain ()) ~input ~ready in
  let sim = sim [ ("valid", s.valid); ("byte", s.byte); ("last", s.last) ] in
  reset sim;

  let got = Buffer.create 16 in
  let waiting = ref None in
  let lasts = ref 0 in
  for _ = 1 to (String.length input * 20) + 20 do
    let r = Random.State.int rng 100 < ready_pct in
    set sim "ready" (Bits.of_bool r);
    Cyclesim.cycle sim;
    let valid = get_bool sim "valid" in
    let byte = get_int sim "byte" in
    (match !waiting with
    | Some b when not valid ->
        raise_s [%message "valid dropped unexpectedly" (b : int)]
    | Some b when b <> byte ->
        raise_s [%message "byte mismatch" (b : int) (byte : int)]
    | _ -> ());
    if valid && r then (
      Buffer.add_char got (Char.of_int_exn byte);
      if get_bool sim "last" then incr lasts;
      waiting := None)
    else if valid then waiting := Some byte
  done;

  let got = Buffer.contents got in
  print_s
    [%message
      ""
        ~bytes:(String.length got : int)
        ~same:(String.equal got input : bool)
        (!lasts : int)]

let%expect_test "one_byte" =
  run "x";
  [%expect {| ((bytes 1) (same true) (!lasts 1)) |}]

let%expect_test "text" =
  run "Hello\nworld\n";
  [%expect {| ((bytes 12) (same true) (!lasts 1)) |}]

let%expect_test "ready every cycle" =
  run ~ready_pct:100 "1234567890";
  [%expect {| ((bytes 10) (same true) (!lasts 1)) |}]

let%expect_test "random" =
  run ~ready_pct:20 (random_input (Random.State.make [| 2 |]) 256);
  [%expect {| ((bytes 256) (same true) (!lasts 1)) |}]
