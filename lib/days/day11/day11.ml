open! Base
open Hardcaml
open Signal
module Vga = Quartzite_de10_lite.De10_lite.Peripherals.Vga

let number = 11
let bits = 64
let count_bits = 48
let line_len = 64
let max_intervals = 256
let i_bits = 8
let target = 2026
let inf = 1 lsl 61
let palette = Array.create ~len:16 0

module Event = struct
  (* kind:
      0: a line has run (its text, part 1's acc after it, the intervals now)
      1: done. part 2 is in [part2] *)
  type 'a t = {
    kind : 'a;
    index : 'a; [@bits 8]
    line : 'a array; [@length line_len] [@bits 8]
    acc : 'a; [@bits bits]
    intervals : 'a; [@bits 9]
    part2 : 'a; [@bits count_bits]
  }
  [@@deriving hardcaml]
end

module State = struct
  type t =
    | Init
    | Parse
    | Tail
    | Run
    | Fetch_a
    | Load_a
    | Fetch_b
    | Load_b
    | Merge
    | Flush
    | Send
    | Scan
    | Scan_load
    | Done
  [@@deriving sexp_of, compare ~localize, enumerate]
end

let k64 x = of_int ~width:bits x
let smax a b = mux2 (a >+ b) a b
let smin a b = mux2 (a <+ b) a b

let solver _ (domain : Quartzite.Domain.t) ~(input : Aof.Input_stream.t)
    ~event_ready =
  let spec = Quartzite.Domain.reg_spec domain in
  let open Always in
  let sm = State_machine.create (module State) spec in
  let v w = Variable.reg spec ~width:w in
  let byte = input.byte in

  (* the line being read: (text, and numbers in it as they go past) *)
  let line = Array.init line_len ~f:(fun _ -> v 8) in
  let len = v 7 in
  let num = v bits and in_num = v 1 and neg = v 1 and minus = v 1 in
  let nums = v 2 in
  let x = v bits and y = v bits in
  let is_add = v 1 and cond = v 2 in
  let last = v 1 in
  let index = v 8 in

  (* parte 1 *)
  let acc = v bits in

  (* part 2 (intervals in two halves of one ram, taken in turn) *)
  let buf = v 1 in
  let n = v 9 in
  let ia = v 9 and ib = v 9 in
  let a_lo = v bits
  and a_hi = v bits
  and a_m = v count_bits
  and a_v = v 1
  and a_done = v 1 in
  let b_lo = v bits
  and b_hi = v bits
  and b_m = v count_bits
  and b_v = v 1
  and b_done = v 1 in
  let o_lo = v bits and o_hi = v bits and o_m = v count_bits and o_v = v 1 in
  let no = v 9 in
  let part2 = v count_bits in
  let pending = v 1 and ev_kind = v 1 in
  let error = v 1 and finished = v 1 in
  let is_digit = byte >=: of_char '0' &: (byte <=: of_char '9') in
  let digit = uresize (sel_bottom byte 4) bits in
  let times10 s = sll s 3 +: sll s 1 in
  let value = mux2 neg.value (negate num.value) num.value in
  let take_number =
    [
      in_num <--. 0;
      nums <-- nums.value +:. 1;
      if_ (nums.value ==:. 0) [ x <-- value ] [ y <-- value ];
    ]
  in

  (* ram: [ lo; hi; count; ] *)
  let w_addr = wire (i_bits + 1)
  and w_data = wire ((2 * bits) + count_bits)
  and w_en = wire 1 in
  let read a = buf.value @: sel_bottom a i_bits in
  let ports =
    Ram.create ~collision_mode:Read_before_write ~size:(2 * max_intervals)
      ~write_ports:
        [|
          {
            write_clock = domain.clock;
            write_address = w_addr;
            write_enable = w_en;
            write_data = w_data;
          };
        |]
      ~read_ports:
        [|
          {
            read_clock = domain.clock;
            read_address = read ia.value;
            read_enable = vdd;
          };
          {
            read_clock = domain.clock;
            read_address = read ib.value;
            read_enable = vdd;
          };
        |]
      ()
  in
  let unpack d =
    ( select d (bits - 1) 0,
      select d ((2 * bits) - 1) bits,
      select d ((2 * bits) + count_bits - 1) (2 * bits) )
  in
  let ra_lo, ra_hi, ra_m = unpack ports.(0)
  and rb_lo, rb_hi, rb_m = unpack ports.(1) in

  (* what the condition picks ([lo, hi] from the values it applies to) *)
  let none = cond.value ==:. 0 and below = cond.value ==:. 1 in
  let hit_lo =
    mux2 none (k64 (-inf)) (mux2 below (k64 (-inf)) (y.value +:. 1))
  in
  let hit_hi = mux2 none (k64 inf) (mux2 below (y.value -:. 1) (k64 inf)) in
  let miss_lo = mux2 below y.value (k64 (-inf)) in
  let miss_hi = mux2 below (k64 inf) y.value in

  (* moved stream reads backwards when mirrored *)
  let b_first = mux2 is_add.value (zero 9) (n.value -:. 1) in
  let b_next = mux2 is_add.value (ib.value +:. 1) (ib.value -:. 1) in
  let b_end =
    mux2 is_add.value (ib.value ==: n.value -:. 1) (ib.value ==:. 0)
  in

  let wr_en = v 1
  and wr_addr = v (i_bits + 1)
  and wr_data = v ((2 * bits) + count_bits) in
  let write_out =
    [
      wr_en <--. 1;
      wr_addr <-- ~:(buf.value) @: sel_bottom no.value i_bits;
      wr_data <-- concat_msb [ o_m.value; o_hi.value; o_lo.value ];
    ]
  in
  let emit lo hi m =
    [
      if_
        (o_v.value &: (o_m.value ==: m) &: (o_hi.value +:. 1 ==: lo))
        [ o_hi <-- hi ]
        [
          o_lo <-- lo;
          o_hi <-- hi;
          o_m <-- m;
          o_v <--. 1;
          when_ o_v.value (proc write_out :: [ no <-- no.value +:. 1 ]);
        ];
    ]
  in
  w_addr <== mux2 (sm.is Init) (zero (i_bits + 1)) wr_addr.value;
  w_data
  <== mux2 (sm.is Init)
        (concat_msb [ uresize (one 1) count_bits; k64 inf; k64 (-inf) ])
        wr_data.value;
  w_en <== (sm.is Init |: wr_en.value);

  compile
    [
      wr_en <--. 0;
      when_ event_ready [ pending <--. 0 ];
      sm.switch
        [
          (Init, [ n <--. 1; acc <--. target; sm.set_next Parse ]);
          ( Parse,
            [
              when_
                (input.valid &: ~:(pending.value))
                [
                  last <-- input.last;
                  when_
                    (byte <>: of_char '\n' &: (byte <>: of_char '\r'))
                    [
                      proc
                        (Array.to_list
                           (Array.mapi line ~f:(fun i c ->
                                when_ (len.value ==:. i) [ c <-- byte ])));
                      if_ (len.value ==:. line_len)
                        [ error <--. 1 ]
                        [ len <-- len.value +:. 1 ];
                    ];
                  (* '-' is a minus sign only if a digit is next *)
                  minus <-- (byte ==: of_char '-');
                  if_ is_digit
                    [
                      num
                      <-- mux2 in_num.value (times10 num.value +: digit) digit;
                      when_ ~:(in_num.value) [ neg <-- minus.value ];
                      in_num <--. 1;
                    ]
                    [ when_ in_num.value take_number ];
                  when_ (byte ==: of_char '+') [ is_add <--. 1 ];
                  when_ (byte ==: of_char '<') [ cond <--. 1 ];
                  when_ (byte ==: of_char '>') [ cond <--. 2 ];
                  when_
                    (byte ==: of_char '\n' |: input.last
                    &: (len.value <>:. 0 |: is_digit))
                    [ sm.set_next Tail ];
                  when_
                    (input.last &: (len.value ==:. 0) &: ~:is_digit
                    &: (byte ==: of_char '\n' |: (byte ==: of_char '\r')))
                    [ ia <--. 0; part2 <--. 0; sm.set_next Scan ];
                ];
            ] );
          (* a number at the end, with no newline after it *)
          (Tail, [ when_ in_num.value take_number; sm.set_next Run ]);
          (* part 1 is one instruction. part 2 starts the merge *)
          ( Run,
            let a = acc.value in
            let hit =
              none
              |: (below &: (a <+ y.value))
              |: (cond.value ==:. 2 &: (a >+ y.value))
            in
            [
              when_ hit
                [ acc <-- mux2 is_add.value (a +: x.value) (x.value -: a) ];
              ia <--. 0;
              ib <-- b_first;
              a_v <--. 0;
              b_v <--. 0;
              o_v <--. 0;
              no <--. 0;
              a_done <-- none;
              b_done <--. 0;
              sm.set_next Merge;
            ] );
          (Fetch_a, [ sm.set_next Load_a ]);
          ( Load_a,
            let lo = smax ra_lo miss_lo and hi = smin ra_hi miss_hi in
            [
              ia <-- ia.value +:. 1;
              when_ (ia.value ==: n.value -:. 1) [ a_done <--. 1 ];
              when_ (lo <=+ hi)
                [ a_lo <-- lo; a_hi <-- hi; a_m <-- ra_m; a_v <--. 1 ];
              sm.set_next Merge;
            ] );
          (Fetch_b, [ sm.set_next Load_b ]);
          ( Load_b,
            let lo = smax rb_lo hit_lo and hi = smin rb_hi hit_hi in
            [
              ib <-- b_next;
              when_ b_end [ b_done <--. 1 ];
              when_ (lo <=+ hi)
                [
                  b_lo <-- mux2 is_add.value (lo +: x.value) (x.value -: hi);
                  b_hi <-- mux2 is_add.value (hi +: x.value) (x.value -: lo);
                  b_m <-- rb_m;
                  b_v <--. 1;
                ];
              sm.set_next Merge;
            ] );
          ( Merge,
            [
              if_
                (~:(a_v.value) &: ~:(a_done.value))
                [ sm.set_next Fetch_a ]
                [
                  if_
                    (~:(b_v.value) &: ~:(b_done.value))
                    [ sm.set_next Fetch_b ]
                    [
                      if_
                        (~:(a_v.value) &: ~:(b_v.value))
                        [ sm.set_next Flush ]
                        [
                          if_
                            (a_v.value
                            &: (~:(b_v.value) |: (a_lo.value <+ b_lo.value)))
                            (let e =
                               mux2 b_v.value
                                 (smin a_hi.value (b_lo.value -:. 1))
                                 a_hi.value
                             in
                             emit a_lo.value e a_m.value
                             @ [
                                 if_ (e ==: a_hi.value)
                                   [ a_v <--. 0 ]
                                   [ a_lo <-- e +:. 1 ];
                               ])
                            [
                              if_
                                (b_v.value
                                &: (~:(a_v.value) |: (b_lo.value <+ a_lo.value))
                                )
                                (let e =
                                   mux2 a_v.value
                                     (smin b_hi.value (a_lo.value -:. 1))
                                     b_hi.value
                                 in
                                 emit b_lo.value e b_m.value
                                 @ [
                                     if_ (e ==: b_hi.value)
                                       [ b_v <--. 0 ]
                                       [ b_lo <-- e +:. 1 ];
                                   ])
                                (let e = smin a_hi.value b_hi.value in
                                 emit a_lo.value e (a_m.value +: b_m.value)
                                 @ [
                                     if_ (e ==: a_hi.value)
                                       [ a_v <--. 0 ]
                                       [ a_lo <-- e +:. 1 ];
                                     if_ (e ==: b_hi.value)
                                       [ b_v <--. 0 ]
                                       [ b_lo <-- e +:. 1 ];
                                   ]);
                            ];
                        ];
                    ];
                ];
            ] );
          (* last interval out, and new list becomes the current one *)
          ( Flush,
            [
              when_ o_v.value [ proc write_out ];
              n <-- no.value +: uresize o_v.value 9;
              when_
                (no.value +: uresize o_v.value 9 >=:. max_intervals)
                [ error <--. 1 ];
              buf <-- ~:(buf.value);
              pending <--. 1;
              ev_kind <--. 0;
              sm.set_next Send;
            ] );
          ( Send,
            [
              when_ ~:(pending.value)
                [
                  index <-- index.value +:. 1;
                  len <--. 0;
                  proc (Array.to_list (Array.map line ~f:(fun c -> c <--. 0)));
                  nums <--. 0;
                  in_num <--. 0;
                  is_add <--. 0;
                  cond <--. 0;
                  if_ last.value
                    [ ia <--. 0; part2 <--. 0; sm.set_next Scan ]
                    [ sm.set_next Parse ];
                ];
            ] );
          (Scan, [ sm.set_next Scan_load ]);
          ( Scan_load,
            [
              when_
                (ra_lo <=+ k64 target &: (k64 target <=+ ra_hi))
                [ part2 <-- ra_m ];
              ia <-- ia.value +:. 1;
              if_
                (ia.value ==: n.value -:. 1)
                [
                  finished <--. 1;
                  pending <--. 1;
                  ev_kind <--. 1;
                  sm.set_next Done;
                ]
                [ sm.set_next Scan ];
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
    Aof.Day_intf.input_ready = sm.is Parse &: ~:(pending.value);
    event =
      {
        valid = pending.value;
        data =
          {
            Event.kind = ev_kind.value;
            index = index.value;
            line = Array.map line ~f:(fun c -> c.value);
            acc = acc.value;
            intervals = n.value;
            part2 = part2.value;
          };
      };
    part1 = answer finished.value acc.value;
    part2 = answer finished.value part2.value;
    error = error.value;
  }

let labels =
  [
    (0, 22, "    Day 11: Sprawling Warehouse    ");
    (2, 2, "Part 1:  acc =");
    (3, 2, "Part 2:");
    (4, 2, "intervals:");
    (5, 2, "the last lines run:");
  ]

let list_top = 7
let list_rows = 20
let ring = 32

module Overlay = struct
  type 'a t = {
    text_row : 'a; [@bits 5]
    text_column : 'a; [@bits 7]
    text_char : 'a; [@bits 8]
    text_enable : 'a;
  }
  [@@deriving hardcaml]
end

module Vis_state = struct
  type t = Clear | Labels | Idle | Row_read | Row | Count | Convert | Digits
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
  let n = v 12 in
  let r = v 5 in
  let field = v 1 in
  let di = v 5 in
  let started = v 1 in
  let out_row = v 5 and out_col = v 7 and out_char = v 8 and out_en = v 1 in
  let put row col ch =
    [ out_row <-- row; out_col <-- col; out_char <-- ch; out_en <--. 1 ]
  in

  (* the last ring lines' text *)
  let k = uresize q.index 9 -:. (list_rows - 1) +: uresize r.value 9 in
  let lines =
    (Ram.create ~collision_mode:Read_before_write ~size:ring
       ~write_ports:
         [|
           {
             write_clock = domain.clock;
             write_address = sel_bottom e.index 5;
             write_enable = sm.is Idle &: event.valid &: ~:(e.kind);
             write_data = concat_lsb (Array.to_list e.line);
           };
         |]
       ~read_ports:
         [|
           {
             read_clock = domain.clock;
             read_address = sel_bottom k 5;
             read_enable = vdd;
           };
         |]
       ()).(0)
  in
  let label_chars =
    List.concat_map labels ~f:(fun (rr, cc, s) ->
        String.to_list s |> List.mapi ~f:(fun j ch -> (rr, cc + j, ch)))
  in
  let bcd_busy = wire 1 in
  let neg = msb q.acc &: ~:(field.value) in
  let value =
    mux2 field.value (uresize q.part2 bits) (mux2 neg (negate q.acc) q.acc)
  in
  let digits, busy =
    Aof.Bcd.create domain ~start:(sm.is Convert &: (n.value ==:. 0)) ~value
  in
  bcd_busy <== busy;
  let nd = List.length digits in
  let dg = mux di.value digits in
  let num3 x = Aof.Decimal.(chars (of_binary x ~digits:3)) in

  compile
    [
      out_en <--. 0;
      sm.switch
        [
          ( Clear,
            [
              proc
                (put
                   (sel_bottom (srl n.value 7) 5)
                   (sel_bottom n.value 7) (of_char ' '));
              n <-- n.value +:. 1;
              when_
                (n.value ==:. (30 * 128) - 1)
                [ n <--. 0; sm.set_next Labels ];
            ] );
          ( Labels,
            let pick f = mux n.value (List.map label_chars ~f) in
            [
              proc
                (put
                   (pick (fun (rr, _, _) -> of_int ~width:5 rr))
                   (pick (fun (_, cc, _) -> of_int ~width:7 cc))
                   (pick (fun (_, _, ch) -> of_char ch)));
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
                  r <--. 0;
                  n <--. 0;
                  if_ e.kind
                    [ field <--. 1; sm.set_next Convert ]
                    [ sm.set_next Row_read ];
                ];
            ] );
          (* row r is line index - 19 + r if there is one *)
          (Row_read, [ sm.set_next Row ]);
          ( Row,
            let row = of_int ~width:5 list_top +: uresize r.value 5 in
            let col = sel_bottom n.value 7 in
            let exists = ~:(msb k) in
            let newest = r.value ==:. list_rows - 1 in
            let numch = num3 (k +:. 1) in
            let ch =
              mux2 ~:exists (of_char ' ')
                (mux col
                   ([ mux2 newest (of_char '>') (of_char ' '); of_char ' ' ]
                   @ numch
                   @ [ of_char ' '; of_char ' ' ]
                   @ List.init line_len ~f:(fun j ->
                       let c = select lines ((8 * j) + 7) (8 * j) in
                       mux2 (c ==:. 0) (of_char ' ') c)))
            in
            [
              proc (put row (col +:. 2) ch);
              n <-- n.value +:. 1;
              when_
                (n.value ==:. line_len + 6)
                [
                  n <--. 0;
                  r <-- r.value +:. 1;
                  if_
                    (r.value ==:. list_rows - 1)
                    [ sm.set_next Count ]
                    [ sm.set_next Row_read ];
                ];
            ] );
          (* how many intervals then the accumulator *)
          ( Count,
            [
              proc
                (put (of_int ~width:5 4)
                   (of_int ~width:7 17 +: sel_bottom n.value 7)
                   (mux n.value (num3 q.intervals)));
              n <-- n.value +:. 1;
              when_ (n.value ==:. 2)
                [ n <--. 0; field <--. 0; sm.set_next Convert ];
            ] );
          ( Convert,
            [
              when_
                (n.value ==:. 0 &: ~:(field.value))
                [
                  proc
                    (put (of_int ~width:5 2) (of_int ~width:7 16)
                       (mux2 neg (of_char '-') (of_char ' ')));
                ];
              n <-- n.value +:. 1;
              when_
                (n.value <>:. 0 &: ~:bcd_busy)
                [ n <--. 0; di <--. nd - 1; started <--. 0; sm.set_next Digits ];
            ] );
          (* most sig digit first, and leading zeros blank *)
          ( Digits,
            let row =
              mux2 field.value (of_int ~width:5 3) (of_int ~width:5 2)
            in
            let col =
              of_int ~width:7 17
              +: uresize (of_int ~width:5 (nd - 1) -: di.value) 7
            in
            let show = started.value |: (dg <>:. 0) |: (di.value ==:. 0) in
            [
              if_ show
                [
                  proc (put row col (of_char '0' |: uresize dg 8));
                  started <--. 1;
                ]
                [ proc (put row col (of_char ' ')) ];
              di <-- di.value -:. 1;
              when_ (di.value ==:. 0) [ sm.set_next Idle ];
            ] );
        ];
    ];

  let state =
    Overlay.Of_signal.pack
      {
        Overlay.text_row = out_row.value;
        text_column = out_col.value;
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
            column = o.text_column;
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

