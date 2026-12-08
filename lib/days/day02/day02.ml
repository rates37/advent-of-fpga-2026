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
                    (Array.to_list
                       (Array.mapi counts ~f:(fun i n ->
                            when_ (q ==:. i) [ n <-- n.value -:. 1 ])));
                  sm.set_next Send;
                ]
                [ finished <--. 1; sm.set_next Done ];
            ] );
          (Done, []);
        ];
    ];
  let answer valid value =
    {
      Aof.Day_intf.valid = reg spec valid;
      value = reg spec (uresize value 64);
      point = None;
    }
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
let dots =
  [
    (320, 128, 6, 36);
    (424, 188, 11, 56);
    (424, 308, 19, 56);
    (320, 368, 24, 36);
    (216, 308, 19, 19);
    (216, 188, 11, 19);
  ]

let labels =
  [
    (2, 22, "    Day 2: Fulminating Farmland    ");
    (28, 6, "Part 1:");
    (* spaces clear the last run's answer if resetting, since the text RAM isn't reset *)
    (28, 46, "Part 2:            ");
  ]

module Overlay = struct
  type 'a t = {
    at : 'a; [@bits 3]
    text_row : 'a; [@bits 5]
    text_col : 'a; [@bits 7]
    text_char : 'a; [@bits 8]
    text_enable : 'a;
  }
  [@@deriving hardcaml]
end

module Vis_state = struct
  type t = Labels | Idle | Text | Move
  [@@deriving sexp_of, compare ~localize, enumerate]
end

let visualiser _ (domain : Quartzite.Domain.t)
    ~(event : Signal.t Event.t Aof.Stream.t) ~frame_tick =
  let spec = Quartzite.Domain.reg_spec domain in
  let open Always in
  let sm = State_machine.create (module Vis_state) spec in
  let v w = Variable.reg spec ~width:w in
  let n = v 6 in
  let at = v 3 in
  let target = v 3 in
  let steps = v 3 in
  let timer = v 2 in
  let part2 = v 1 in
  let counts = Array.init 6 ~f:(fun _ -> v count_bits) in
  let e = event.data in
  let total = v 17 in
  let label_chars =
    List.concat_map labels ~f:(fun (row, col, s) ->
        String.to_list s |> List.mapi ~f:(fun i c -> (row, col + i, of_char c)))
  in
  (* counts by each dot, then the total *)
  let fields =
    List.concat_mapi
      (List.map dots ~f:(fun (_, _, row, col) -> (row, col)) @ [ (28, 14) ])
      ~f:(fun i (row, col) -> List.init 5 ~f:(fun j -> (i, j, row, col + j)))
  in

  (* value picked a cycle ahead and registered, so its conversion starts from register
     everything else follows [nd] a cycle behind [n] *)
  let nd = reg spec n.value in
  let value =
    reg spec
      (mux
         (mux n.value
            (List.map fields ~f:(fun (i, _, _, _) -> of_int ~width:3 i)))
         (List.map (Array.to_list counts) ~f:(fun c -> uresize c.value 17)
         @ [ total.value ]))
  in
  let pick f = mux nd (List.map fields ~f) in
  let digit = pick (fun (_, j, _, _) -> of_int ~width:3 j) in
  let step last next =
    [
      n <-- n.value +:. 1;
      when_ (n.value ==:. last) [ n <--. 0; sm.set_next next ];
    ]
  in
  compile
    [
      sm.switch
        [
          (Labels, step (List.length label_chars - 1) Text);
          ( Idle,
            [
              when_ event.valid
                [
                  proc
                    (Array.to_list
                       (Array.mapi counts ~f:(fun i c -> c <-- e.counts.(i))));
                  total <-- uresize e.total 17;
                  target <-- e.at;
                  steps <-- e.steps;
                  part2 <-- e.part2;
                  when_ (e.part2 &: ~:(part2.value)) [ at <--. 0 ];
                  sm.set_next Text;
                ];
            ] );
          (Text, step (List.length fields - 1) Move);
          ( Move,
            [
              if_
                (steps.value ==:. 0 |: event.valid)
                [ at <-- target.value; steps <--. 0; sm.set_next Idle ]
                [
                  when_ frame_tick
                    [
                      timer <-- timer.value +:. 1;
                      when_ (timer.value ==:. 3)
                        [
                          at <-- mux2 (at.value ==:. 5) (zero 3) (at.value +:. 1);
                          steps <-- steps.value -:. 1;
                        ];
                    ];
                ];
            ] );
        ];
    ];
  let at_ row col c = concat_msb [ of_int ~width:5 row; col; c ] in
  let label =
    mux nd
      (List.map label_chars ~f:(fun (row, col, c) ->
           at_ row (of_int ~width:7 col) c))
  in
  let field =
    let chars = Aof.Decimal.(chars (of_binary value ~digits:5)) in
    let col = pick (fun (_, _, _, col) -> of_int ~width:7 col) in
    let col =
      col +: mux2 (part2.value &: (nd >=:. 30)) (of_int ~width:7 40) (zero 7)
    in
    concat_msb
      [ pick (fun (_, _, row, _) -> of_int ~width:5 row); col; mux digit chars ]
  in
  (* register path to text RAM since long path *)
  let text = reg spec (mux2 (reg spec (sm.is Labels)) label field) in
  let state =
    Overlay.Of_signal.pack
      {
        Overlay.at = at.value;
        text_row = select text 19 15;
        text_col = select text 14 8;
        text_char = select text 7 0;
        text_enable = reg spec (reg spec (sm.is Labels |: sm.is Text));
      }
  in
  let create scope pixel_clock state =
    let o = Overlay.Of_signal.unpack state in
    let text =
      Vga.Text_mode.layer ~foreground:0xaaaaaa
        (module Quartzite_de10_lite.De10_lite.Device)
        scope pixel_clock ~write_clock:domain.clock
        ~write:
          {
            Quartzite_drivers.Vga_text_mode.Write.row = o.text_row;
            column = o.text_col;
            character = o.text_char;
            enable = o.text_enable;
          }
        ~scroll:(zero 5)
    in
    let pspec =
      Quartzite.Domain.reg_spec
        (Quartzite_drivers.Vga.Pixel_clock.domain pixel_clock)
    in
    let wheel =
      Quartzite_drivers.Vga.Layer.build timing ~latency:1 ~f:(fun ~x ~y ->
          let at = reg pspec ~enable:(x ==:. 0 &: (y ==:. 0)) o.at in
          let near cx cy r =
            x >=:. cx - r &: (x <:. cx + r) &: (y >=:. cy - r) &: (y <:. cy + r)
          in
          let colour c = of_int ~width:24 c in
          let dot, dot_colour =
            List.fold2_exn dots rgb
              ~init:(gnd, colour 0)
              ~f:(fun (any, col) (cx, cy, _, _) c ->
                let hit = near cx cy 10 in
                (any |: hit, mux2 hit (colour c) col))
          in
          let robot =
            mux at
              (List.map dots ~f:(fun (cx, cy, _, _) ->
                   near cx cy 16 &: ~:(near cx cy 13)))
          in
          let d s = reg pspec s in
          {
            Quartzite_drivers.Vga.Layer.colour =
              Vga.of_rgb24_signal (d (mux2 robot (colour 0xffffff) dot_colour));
            opaque = d (dot |: robot);
          })
    in
    [ wheel; text ]
  in
  {
    Aof.Day_intf.event_ready = sm.is Idle;
    write = Aof.Screen.no_write;
    layers = { state; create };
  }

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
