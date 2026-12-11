open! Base
open Hardcaml
open Signal
module Vga = Quartzite_de10_lite.De10_lite.Peripherals.Vga

let number = 8
let i_bits = 50
let max_seed = 16
let max_len = 16
let part_2_offset = 100_000_000_000_000
let root_bits = 27
let palette = Array.create ~len:16 0

module Event = struct
  type 'a t = {
    part2 : 'a;
    k : 'a; [@bits 4]
    i : 'a; [@bits i_bits]
    found : 'a;
    letter : 'a; [@bits 5]
    seed : 'a array; [@length max_seed] [@bits 5]
    seed_len : 'a; [@bits 5]
  }
  [@@deriving hardcaml]
end

module State = struct
  type t = Parse | Begin | Show | Sqrt | Hop | Hop2 | Done
  [@@deriving sexp_of, compare ~localize, enumerate]
end

let letter_of_byte b =
  sel_bottom (b -:. 96) 5 (* all lower case letters, 'a' = 96 *)

let solver _ (domain : Quartzite.Domain.t) ~(input : Aof.Input_stream.t)
    ~event_ready =
  let spec = Quartzite.Domain.reg_spec domain in
  let open Always in
  let sm = State_machine.create (module State) spec in
  let v w = Variable.reg spec ~width:w in
  let line = v 2 in
  let colon = v 1 in
  let seed = Array.init max_seed ~f:(fun _ -> v 5) in
  let l = v 5 in
  let num = v i_bits in
  let start = v i_bits in
  let len = v 5 in
  let part2 = v 1 in
  let k = v 4 in
  let i = v i_bits in
  let rad = v (2 * root_bits) in
  let rem = v (root_bits + 2) in
  let root = v root_bits in
  let step = v 5 in
  let answers = Array.init 2 ~f:(fun _ -> v 60) in
  let error = v 1 in
  let finished = v 1 in
  let byte = input.byte in

  let is_digit = byte >=: of_char '0' &: (byte <=: of_char '9') in
  let is_letter = byte >=: of_char 'a' &: (byte <=: of_char 'z') in
  let found = i.value <: uresize l.value i_bits in
  let letter =
    mux (sel_bottom i.value 4)
      (Array.to_list (Array.map seed ~f:(fun r -> r.value)))
  in
  let base =
    start.value -:. 1
    +: mux2 part2.value (of_int ~width:i_bits part_2_offset) (zero i_bits)
  in

  let hop_n = v i_bits in
  let hop_prev = v i_bits in
  let n_now =
    let m = root.value in
    uresize (srl (mux2 (lsb m) m (m -:. 1) +:. 1) 1) i_bits
  in

  let prev_now =
    uresize l.value i_bits
    +: srl
         (uresize
            (sel_bottom n_now root_bits *: sel_bottom (n_now -:. 1) root_bits)
            i_bits)
         1
  in
  let next_i = sll hop_n.value 1 -:. 2 -: (i.value -: hop_prev.value) in

  compile
    [
      sm.switch
        [
          ( Parse,
            [
              when_ input.valid
                [
                  when_ (byte ==: of_char ':') [ colon <--. 1 ];
                  when_
                    (is_letter &: colon.value &: (line.value ==:. 0))
                    [
                      proc
                        (Array.to_list
                           (Array.mapi seed ~f:(fun j r ->
                                when_ (l.value ==:. j)
                                  [ r <-- letter_of_byte byte ])));
                      if_ (l.value ==:. max_seed)
                        [ error <--. 1 ]
                        [ l <-- l.value +:. 1 ];
                    ];
                  when_ is_digit
                    [
                      num
                      <-- sll num.value 3 +: sll num.value 1
                          +: uresize (sel_bottom byte 4) i_bits;
                    ];
                  when_
                    (byte ==: of_char '\n' |: input.last)
                    [
                      (let total =
                         mux2 is_digit
                           (sll num.value 3 +: sll num.value 1
                           +: uresize (sel_bottom byte 4) i_bits)
                           num.value
                       in
                       proc
                         [
                           when_ (line.value ==:. 1) [ start <-- total ];
                           when_ (line.value ==:. 2)
                             [
                               len <-- uresize total 5;
                               when_ (total >:. max_len) [ error <--. 1 ];
                             ];
                         ]);
                      num <--. 0;
                      colon <--. 0;
                      when_
                        (byte ==: of_char '\n')
                        [ line <-- line.value +:. 1 ];
                    ];
                  when_ input.last [ k <--. 0; part2 <--. 0; sm.set_next Begin ];
                ];
            ] );
          (Begin, [ i <-- base +: uresize k.value i_bits; sm.set_next Show ]);
          ( Show,
            [
              when_ event_ready
                [
                  if_ found
                    [
                      proc
                        (List.init 2 ~f:(fun p ->
                             when_ (part2.value ==:. p)
                               [
                                 (* the first 12 letters, 5 bits each, first letter on top *)
                                 when_ (k.value <:. 12)
                                   [
                                     answers.(p)
                                     <-- (answers.(p).value
                                         |: log_shift sll (uresize letter 60)
                                              (mux k.value
                                                 (List.init 12 ~f:(fun j ->
                                                      of_int ~width:6
                                                        (55 - (5 * j))))));
                                   ];
                               ]));
                      if_
                        (k.value ==: uresize (len.value -:. 1) 4)
                        [
                          k <--. 0;
                          if_ part2.value
                            [ finished <--. 1; sm.set_next Done ]
                            [ part2 <--. 1; sm.set_next Begin ];
                        ]
                        [ k <-- k.value +:. 1; sm.set_next Begin ];
                    ]
                    [
                      rad
                      <-- uresize
                            (sll (i.value -: uresize l.value i_bits) 3 +:. 1)
                            (2 * root_bits);
                      rem <--. 0;
                      root <--. 0;
                      step <--. 0;
                      sm.set_next Sqrt;
                    ];
                ];
            ] );
          ( Sqrt,
            let r = sel_bottom rem.value root_bits @: sel_top rad.value 2 in
            let trial =
              uresize (root.value @: of_int ~width:2 1) (root_bits + 2)
            in
            let take = r >=: trial in
            [
              rem <-- mux2 take (r -: trial) r;
              root <-- sel_bottom root.value (root_bits - 1) @: take;
              rad <-- sll rad.value 2;
              step <-- step.value +:. 1;
              when_ (step.value ==:. root_bits - 1) [ sm.set_next Hop ];
            ] );
          (Hop, [ hop_n <-- n_now; hop_prev <-- prev_now; sm.set_next Hop2 ]);
          ( Hop2,
            [
              if_ (next_i >=: i.value)
                [ error <--. 1; finished <--. 1; sm.set_next Done ]
                [ i <-- next_i; sm.set_next Show ];
            ] );
          (Done, []);
        ];
    ];
  let answer valid value =
    {
      Aof.Day_intf.point = None;
      valid = reg spec valid;
      value = reg spec (uresize value 64);
    }
  in
  {
    Aof.Day_intf.input_ready = sm.is Parse;
    event =
      {
        valid = sm.is Show;
        data =
          {
            Event.part2 = part2.value;
            k = k.value;
            i = i.value;
            found;
            letter;
            seed = Array.map seed ~f:(fun r -> r.value);
            seed_len = l.value;
          };
      };
    part1 = answer (part2.value |: finished.value) answers.(0).value;
    part2 = answer finished.value answers.(1).value;
    error = error.value;
  }

(* visualiser (just text fo today) *)
let labels =
  [
    (0, 28, "    Day 8: Word Pass    ");
    (2, 2, "seed");
    (4, 2, "part 1  ________________");
    (5, 2, "part 2  ________________");
  ]

let first_row = 9
let word_col = 10

module Overlay = struct
  type 'a t = {
    text_row : 'a; [@bits 5]
    text_col : 'a; [@bits 7]
    text_char : 'a; [@bits 8]
    text_enable : 'a;
  }
  [@@deriving hardcaml]
end

module Vis_state = struct
  type t =
    | Wipe
    | Labels
    | Idle
    | Row_clear
    | Seed_text
    | Arrow
    | Convert
    | Digits
    | Equals
    | Word
  [@@deriving sexp_of, compare ~localize, enumerate]
end

let visualiser _ (domain : Quartzite.Domain.t)
    ~(event : Signal.t Event.t Aof.Stream.t) ~frame_tick:_ =
  let spec = Quartzite.Domain.reg_spec domain in
  let open Always in
  let sm = State_machine.create (module Vis_state) spec in
  let v w = Variable.reg spec ~width:w in
  let e = event.data in
  let ev = Event.Of_always.reg spec in
  let q = Event.Of_always.value ev in
  let n = v 8 in
  let wrow = v 5 in
  let col = v 7 in
  let fresh = v 1 in
  let seed_shown = v 1 in
  let started = v 1 in
  let out_row = v 5 in
  let out_col = v 7 in
  let out_char = v 8 in
  let out_en = v 1 in

  let put row c ch =
    [ out_row <-- row; out_col <-- c; out_char <-- ch; out_en <--. 1 ]
  in
  let ascii l = of_char '`' +: uresize l 8 in
  let row = of_int ~width:5 first_row +: uresize q.k 5 in
  let bcd_busy = wire 1 in
  let digits, busy =
    Aof.Bcd.create domain ~start:(sm.is Convert &: (n.value ==:. 0)) ~value:q.i
  in
  bcd_busy <== busy;
  let nd = List.length digits in
  let digit = mux (of_int ~width:5 (nd - 1) -: uresize n.value 5) digits in
  let label_chars =
    List.concat_map labels ~f:(fun (r, c, s) ->
        String.to_list s |> List.mapi ~f:(fun i ch -> (r, c + i, ch)))
  in
  let label =
    mux n.value (List.map label_chars ~f:(fun (r, _, _) -> of_int ~width:5 r))
  in
  let label_col =
    mux n.value (List.map label_chars ~f:(fun (_, c, _) -> of_int ~width:7 c))
  in
  let label_ch =
    mux n.value (List.map label_chars ~f:(fun (_, _, ch) -> of_char ch))
  in
  let after_digits =
    [
      n <--. 0;
      if_ q.found [ sm.set_next Equals ] [ fresh <--. 0; sm.set_next Idle ];
    ]
  in

  compile
    [
      sm.switch
        [
          ( Wipe,
            [
              proc (put wrow.value (sel_bottom n.value 7) (of_char ' '));
              n <-- n.value +:. 1;
              when_ (n.value ==:. 79)
                [
                  n <--. 0;
                  wrow <-- wrow.value +:. 1;
                  when_ (wrow.value ==:. 29)
                    [ fresh <--. 1; sm.set_next Labels ];
                ];
            ] );
          ( Labels,
            [
              proc (put label label_col label_ch);
              n <-- n.value +:. 1;
              when_
                (n.value ==:. List.length label_chars - 1)
                [ n <--. 0; sm.set_next Idle ];
            ] );
          ( Idle,
            [
              when_ event.valid
                [
                  Event.Of_always.assign ev e;
                  n <--. 0;
                  if_ fresh.value
                    [ sm.set_next Row_clear ]
                    [ sm.set_next Arrow ];
                ];
            ] );
          ( Row_clear,
            [
              proc (put row (sel_bottom n.value 7) (of_char ' '));
              n <-- n.value +:. 1;
              when_ (n.value ==:. 79)
                [
                  n <--. 0;
                  col <--. 2;
                  if_ seed_shown.value
                    [ sm.set_next Convert ]
                    [ sm.set_next Seed_text ];
                ];
            ] );
          ( Seed_text,
            [
              proc
                (put (of_int ~width:5 2)
                   (sel_bottom n.value 7 +:. word_col)
                   (ascii (mux n.value (Array.to_list q.seed))));
              n <-- n.value +:. 1;
              when_
                (n.value ==: uresize q.seed_len 8 -:. 1)
                [ n <--. 0; seed_shown <--. 1; sm.set_next Convert ];
            ] );
          ( Arrow,
            [
              proc
                (put row col.value
                   (mux n.value [ of_char ' '; of_char '>'; of_char ' ' ]));
              col <-- col.value +:. 1;
              n <-- n.value +:. 1;
              when_ (n.value ==:. 2) [ n <--. 0; sm.set_next Convert ];
            ] );
          ( Convert,
            [
              n <-- n.value +:. 1;
              when_
                (n.value <>:. 0 &: ~:bcd_busy)
                [ n <--. 0; started <--. 0; sm.set_next Digits ];
            ] );
          ( Digits,
            [
              when_
                (started.value |: (digit <>:. 0) |: (n.value ==:. nd - 1))
                [
                  proc (put row col.value (of_char '0' |: uresize digit 8));
                  col <-- col.value +:. 1;
                  started <--. 1;
                ];
              n <-- n.value +:. 1;
              when_ (n.value ==:. nd - 1) after_digits;
            ] );
          ( Equals,
            [
              proc
                (put row col.value
                   (mux n.value
                      [ of_char ' '; of_char '='; of_char ' '; ascii q.letter ]));
              col <-- col.value +:. 1;
              n <-- n.value +:. 1;
              when_ (n.value ==:. 3) [ n <--. 0; sm.set_next Word ];
            ] );
          ( Word,
            [
              proc
                (put
                   (mux2 q.part2 (of_int ~width:5 5) (of_int ~width:5 4))
                   (uresize q.k 7 +:. word_col)
                   (ascii q.letter));
              fresh <--. 1;
              sm.set_next Idle;
            ] );
        ];
    ];

  let state =
    Overlay.Of_signal.pack
      {
        Overlay.text_row = out_row.value;
        text_col = out_col.value;
        text_char = out_char.value;
        text_enable = out_en.value;
      }
  in
  let create scope pixel_clock state =
    let o = Overlay.Of_signal.unpack state in
    [
      Vga.Text_mode.layer ~foreground:0xdddddd
        (module Quartzite_de10_lite.De10_lite.Device)
        scope pixel_clock ~write_clock:domain.clock
        ~write:
          {
            Quartzite_drivers.Vga_text_mode.Write.row = o.text_row;
            column = o.text_col;
            character = o.text_char;
            enable = o.text_enable;
          }
        ~scroll:(zero 5);
    ]
  in
  {
    Aof.Day_intf.event_ready = sm.is Idle;
    write = Aof.Screen.no_write;
    layers = { state; create };
  }

let pack word =
  String.foldi (String.prefix word 12) ~init:0 ~f:(fun j acc c ->
      acc lor ((Char.to_int c - Char.to_int 'a' + 1) lsl (55 - (5 * j))))

let reference input =
  let lines =
    String.split_lines input |> List.map ~f:String.strip
    |> List.filter ~f:(Fn.non String.is_empty)
  in
  let after_colon s = String.strip (snd (String.lsplit2_exn s ~on:':')) in
  let seed = after_colon (List.nth_exn lines 0) in
  let start = Int.of_string (after_colon (List.nth_exn lines 1)) in
  let len = Int.of_string (after_colon (List.nth_exn lines 2)) in
  let l = String.length seed in
  let rec get i =
    if i < l then seed.[i]
    else
      let m = Int.of_float (Float.sqrt (Float.of_int ((8 * (i - l)) + 1))) in
      (* fix the float square root up to the exact integer one *)
      let m = ref m in
      while !m * !m > (8 * (i - l)) + 1 do
        Int.decr m
      done;
      while (!m + 1) * (!m + 1) <= (8 * (i - l)) + 1 do
        Int.incr m
      done;
      let m = !m in
      let n = ((if m % 2 = 1 then m else m - 1) + 1) / 2 in
      let prev = l + (n * (n - 1) / 2) in
      get ((2 * n) - 2 - (i - prev))
  in
  let word offset =
    String.init len ~f:(fun j -> get (start - 1 + offset + j))
  in
  (Int64.of_int (pack (word 0)), Int64.of_int (pack (word part_2_offset)))
