open! Core
open Hardcaml
open Harness

(* A fake puzzle for this test: part 1 is byte sum of input, part 2 is the number of bytes in the input *)
module Toy = struct
  open Signal

  let number = 0
  let palette = Array.create ~len:16 0

  module Event = struct
    type 'a t = { byte : 'a [@bits 8] } [@@deriving hardcaml]
  end

  let solver _ (domain : Quartzite.Domain.t) ~(input : Aof.Input_stream.t)
      ~event_ready =
    let spec = Quartzite.Domain.reg_spec domain in
    let take = input.valid &: event_ready in
    let count f = reg_fb spec ~enable:take ~width:64 ~f in
    let finished =
      reg_fb spec ~width:1 ~f:(fun f -> f |: (take &: input.last))
    in
    {
      Aof.Day_intf.input_ready = event_ready;
      event = { valid = input.valid; data = { Event.byte = input.byte } };
      part1 =
        {
          valid = finished;
          value = count (fun s -> s +: uresize input.byte 64);
          point = None;
        };
      part2 =
        { valid = finished; value = count (fun s -> s +:. 1); point = None };
      error = gnd;
    }

  let visualiser _ (domain : Quartzite.Domain.t)
      ~(event : Signal.t Event.t Aof.Stream.t) ~frame_tick:_ =
    let spec = Quartzite.Domain.reg_spec domain in
    let next =
      reg_fb spec ~enable:event.valid ~width:Aof.Screen.address_bits
        ~f:(fun p -> p +:. 1)
    in
    {
      Aof.Day_intf.event_ready = vdd;
      write =
        {
          address = next;
          data = select event.data.byte 3 0;
          enable = event.valid;
        };
      layers = Aof.Day_intf.no_layers;
    }

  let reference input =
    ( String.fold input ~init:0L ~f:(fun s c ->
          Int64.(s + of_int (Char.to_int c))),
      Int64.of_int (String.length input) )
end

module Engine = Aof.Engine.Make (Device) (Toy)

let run ~speed ~step_mode input =
  let i name w = Signal.input name w in
  let e =
    Engine.create (scope ()) (domain ()) ~input ~start:(i "start" 1)
      ~pace:
        {
          frame_tick = i "tick" 1;
          speed = i "speed" 4;
          step_mode = i "step_mode" 1;
          step = i "step" 1;
        }
  in
  let sim =
    sim
      [
        ("finished", e.finished);
        ("part1", e.part1.value);
        ("part2", e.part2.value);
        ("write", e.write.enable);
        ("error", e.error);
      ]
  in
  set_int sim "speed" ~width:4 speed;
  set sim "step_mode" (Bits.of_bool step_mode);
  reset sim;

  (* nothing should happen before start asserted: *)
  for _ = 1 to 20 do
    Cyclesim.cycle sim
  done;

  let early = get_bool sim "write" || get_bool sim "finished" in
  set sim "start" Bits.vdd;
  Cyclesim.cycle sim;
  set sim "start" Bits.gnd;
  let writes = ref 0 in
  let c = ref 0 in
  while (not (get_bool sim "finished")) && !c < 100_000 do
    incr c;
    set sim "tick" (Bits.of_bool (!c % 50 = 0));
    set sim "step" (Bits.of_bool (!c % 7 = 0));
    Cyclesim.cycle sim;
    if get_bool sim "write" then incr writes
  done;
  let p1 = Bits.to_int64 (get sim "part1") in
  let p2 = Bits.to_int64 (get sim "part2") in
  let r1, r2 = Toy.reference input in
  print_s
    [%message
      ""
        (early : bool)
        ~matches_reference:(Int64.(p1 = r1 && p2 = r2) : bool)
        (p1 : int64)
        (p2 : int64)
        (!writes : int)
        ~cycles:(!c : int)]

let input = random_input (Random.State.make [| 7 |]) 300

let%expect_test "full speed" =
  run ~speed:0 ~step_mode:false input;
  [%expect
    {|
  ((early false) (matches_reference true) (p1 37621) (p2 300) (!writes 300)
   (cycles 301))
  |}]

let%expect_test "4 per frame" =
  run ~speed:10 ~step_mode:false input;
  [%expect
    {|
    ((early false) (matches_reference true) (p1 37621) (p2 300) (!writes 300)
     (cycles 3755))
    |}]

let%expect_test "step mode" =
  run ~speed:0 ~step_mode:true input;
  [%expect
    {|
    ((early false) (matches_reference true) (p1 37621) (p2 300) (!writes 300)
     (cycles 2102))
    |}]
