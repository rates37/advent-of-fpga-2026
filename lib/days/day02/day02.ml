(* Given string of waypoint colours and the cyclic string roygbv:
   Part 1: How far is traversed from the starting point following the waypoint colours in order
   Part 2: Reorder so that moves are as long as possible
*)

open! Base
open Hardcaml
open Signal
module Vga = Quartzite_de10_lite.De10_lite.Peripherals.Vga

let number = 2
let count_bits = 16
let total_bits = 24
let palette = Array.create ~len:16 0
let letters = "roygbv"

module Event = struct
  (* one per instruction. [steps] is how far the robot moves around the hexagon to get to [at] *)
  type 'a t = {
    part2 : 'a;
    at : 'a; [@bits 3]
    steps : 'a; [@bits 3]
    counts : 'a array; [@length 6] [@bits count_bits]
    total : 'a; [@bits total_bits]
  }
  [@@deriving hardcaml]
end

module State = struct
  type t = Parse | Send | Find | Done
  [@@deriving sexp_of, compare ~localize, enumerate]
end

(* solver *)
let solver _ (domain : Quartzite.Domain.t) ~(input : Aof.Input_stream.t)
    ~event_ready =
  let spec = Quartzite.Domain.reg_spec domain in
  let open Always in
  let sm = State_machine.create (module State) spec in
  let v w = Variable.reg spec ~width:w in
  let p = v 3 in
  let steps = v 3 in
  let total = v total_bits in
  let counts = Array.init 6 ~f:(fun _ -> v count_bits) in
  let part1 = v total_bits in
  let part2 = v 1 in
  let last_line = v 1 in
  let error = v 1 in
  let finished = v 1 in
  let byte = input.byte in
  let is_letter, c =
    String.foldi letters
      ~init:(gnd, zero 3)
      ~f:(fun i (any, c) l ->
        let hit = byte ==: of_char l in
        (any |: hit, mux2 hit (of_int ~width:3 i) c))
  in
  (* from p to c is ((c-p-1) % 6) + 1 *)
  let dist =
    mux (c @: p.value)
      (List.init 64 ~f:(fun i ->
           of_int ~width:3 ((((i / 8) - (i % 8) + 11) % 6) + 1)))
  in
  let start_part2 =
    [
      part2 <--. 1;
      part1 <-- total.value;
      total <--. 0;
      p <--. 0;
      sm.set_next Find;
    ]
  in
  (* nearest colour with any count remaining *)
  let found, q, hop =
    List.fold
      (List.range 5 (-1) ~stride:(-1))
      ~init:(gnd, zero 3, zero 3)
      ~f:(fun (found, q, hop) k ->
        let col =
          mux p.value
            (List.init 6 ~f:(fun i -> of_int ~width:3 ((i - k + 6) % 6)))
        in
        let left =
          mux col (Array.to_list counts |> List.map ~f:(fun c -> c.value <>:. 0))
        in
        (found |: left, mux2 left col q, mux2 left (of_int ~width:3 (6 - k)) hop))
  in

  compile
    [
      sm.switch
        [
          ( Parse,
            [
              when_ input.valid
                [
                  last_line <-- input.last;
                  if_ is_letter
                    [
                      p <-- c;
                      steps <-- dist;
                      total <-- total.value +: uresize dist total_bits;
                      proc
                        (Array.to_list
                           (Array.mapi counts ~f:(fun i n ->
                                when_ (c ==:. i) [ n <-- n.value +:. 1 ])));
                      sm.set_next Send;
                    ]
                    [
                      when_ (byte <>: of_char '\n') [ error <--. 1 ];
                      when_ input.last start_part2;
                    ];
                ];
            ] );
          ( Send,
            [
              when_ event_ready
                [
                  if_ part2.value
                    [ sm.set_next Find ]
                    [ if_ last_line.value start_part2 [ sm.set_next Parse ] ];
                ];
            ] );
          ( Find,
            [
              if_ found
                [
                  p <-- q;
                  steps <-- hop;
                  total <-- total.value +: uresize hop total_bits;
                  proc
                    (Array.to_list (Array.mapi counts ~f:(fun i n ->
                         when_ (q ==:. i) [ n <-- n.value -:. 1 ])));
                  sm.set_next Send;
                ]
                [ finished <--. 1; sm.set_next Done ];
            ] );
          (Done, []);
        ];
    ];
  let answer valid value =
    { Aof.Day_intf.valid = reg spec valid; value = reg spec (uresize value 64) }
  in
  {
    Aof.Day_intf.input_ready = sm.is Parse;
    event =
      {
        valid = sm.is Send;
        data =
          {
            Event.part2 = part2.value;
            at = p.value;
            steps = steps.value;
            counts = Array.map counts ~f:(fun c -> c.value);
            total = total.value;
          };
      };
    part1 = answer part2.value part1.value;
    part2 = answer finished.value total.value;
    error = error.value;
  }

let timing = Quartzite_drivers.Vga.Timing.vga_640x480_60
let rgb = [ 0xff5555; 0xffaa00; 0xffff55; 0x55ff55; 0x5599ff; 0xaa55ff ]

(* centres for dots *)
let dots = []
let labels = []

module Overlay = struct end
module Vis_state = struct end

(* dummy visualiser: accepts every event and draws nothing, so the solver can be
   tested without a screen *)
let visualiser _ (_domain : Quartzite.Domain.t) ~event:_ ~frame_tick:_ =
  Aof.Day_intf.null_visualiser

let reference input =
  let program =
    String.to_list input |> List.filter_map ~f:(fun c -> String.index letters c)
  in
  let move p c = ((c - p + 11) % 6) + 1 in
  let part1, _ =
    List.fold program ~init:(0, 0) ~f:(fun (t, p) c -> (t + move p c, c))
  in
  let left = Array.create ~len:6 0 in
  List.iter program ~f:(fun c -> left.(c) <- left.(c) + 1);
  let rec go t p n =
    if n = 0 then t
    else
      let c =
        List.find_exn
          (List.init 6 ~f:(fun k -> (p - k + 6) % 6))
          ~f:(fun c -> left.(c) > 0)
      in
      left.(c) <- left.(c) - 1;
      go (t + move p c) c (n - 1)
  in
  (Int64.of_int part1, Int64.of_int (go 0 0 (List.length program)))
