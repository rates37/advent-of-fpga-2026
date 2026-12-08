open! Base
open Hardcaml
open Signal
module Vga = Quartzite_de10_lite.De10_lite.Peripherals.Vga

let number = 5
let bits = 14
let wide = 28
let max_buttons = 12
let label_len = 6
let limit = 9999
let depths = 13

let palette =
  [|
    0x000000;
    0x0000ff;
    0x0040bf;
    0x008080;
    0x00bf40;
    0x00ff00;
    0x00ff00;
    0x00ff00;
    0x40bf00;
    0x808000;
    0xbf4000;
    0xff0000;
    0xff0000;
    0xff0000;
    0x1a1a1a;
    0x000000;
  |]

module Kind = struct
  let append = 0
  let mul = 1
  let div = 2
  let replace = 3
  let oct = 4
  let bksp = 5
end

module Event = struct
  type 'a t = {
    is_button : 'a;
    index : 'a; [@bits 4]
    label : 'a array; [@length label_len] [@bits 8]
    from : 'a; [@bits bits]
    value : 'a; [@bits bits]
    depth : 'a; [@bits 4]
    found : 'a; [@bits bits]
    part1 : 'a; [@bits 32]
    part2 : 'a; [@bits 32]
  }
  [@@deriving hardcaml]
end

module State = struct
  type t =
    | Parse
    | Send_button
    | Clear
    | Start
    | Pop
    | Load
    | Conv
    | Digits
    | Op
    | Div
    | Look
    | Check
    | Send
    | Next
    | Done
  [@@deriving sexp_of, compare ~localize, enumerate]
end

(* digits (most significant first) to binary *)
let of_digits ds ~width:w =
  List.fold ds ~init:(zero w) ~f:(fun acc d ->
      sll acc 3 +: sll acc 1 +: uresize d w)

let solver _ (domain : Quartzite.Domain.t) ~(input : Aof.Input_stream.t)
    ~event_ready =
  let spec = Quartzite.Domain.reg_spec domain in
  let open Always in
  let sm = State_machine.create (module State) spec in
  let v w = Variable.reg spec ~width:w in
  (* the buttons *)
  let nb = v 4 in
  let kinds = Array.init max_buttons ~f:(fun _ -> v 3) in
  let avals = Array.init max_buttons ~f:(fun _ -> v bits) in
  let bvals = Array.init max_buttons ~f:(fun _ -> v 4) in
  let pows = Array.init max_buttons ~f:(fun _ -> v bits) in
  let kind = v 3 in
  let a = v bits in
  let b = v 4 in
  let pow = v bits in
  let digits = v 3 in
  let arrow = v 1 in
  let label = Array.init label_len ~f:(fun _ -> v 8) in
  let llen = v 3 in
  let in_button = v 1 in
  let last = v 1 in

  (* the search *)
  let clr = v bits in
  let head = v bits in
  let tail = v bits in
  let level_end = v bits in

  let depth = v 4 in
  let x = v bits in
  let bcd = v 16 in
  let bi = v 4 in
  let r = v wide in
  let rem = v bits in
  let quo = v bits in
  let step = v 4 in
  let found = v bits in
  let part1 = v 32 in
  let part2 = v 32 in
  let part1_done = v 1 in
  let error = v 1 in
  let finished = v 1 in
  let byte = input.byte in

  let is_digit = byte >=: of_char '0' &: (byte <=: of_char '9') in
  let d = uresize (sel_bottom byte 4) bits in
  let pick arr =
    mux bi.value (Array.to_list (Array.map arr ~f:(fun r -> r.Variable.value)))
  in
  let bk = pick kinds
  and ba = pick avals
  and bb = pick bvals
  and bp = pick pows in

  (* what button [bi] does to x *)
  let result =
    let ds = List.init 4 ~f:(fun i -> Aof.Decimal.digit bcd.value i) in
    (* how many digits x has; 0 is one digit *)
    let ndig =
      mux2 (x.value >=:. 1000) (of_int ~width:3 4)
        (mux2 (x.value >=:. 100) (of_int ~width:3 3)
           (mux2 (x.value >=:. 10) (of_int ~width:3 2) (of_int ~width:3 1)))
    in
    let replaced =
      List.mapi ds ~f:(fun i dd ->
          mux2 (ndig >:. i &: (dd ==: sel_bottom ba 4)) bb dd)
    in
    let octal =
      List.init 5 ~f:(fun i ->
          select (uresize x.value 15) ((3 * i) + 2) (3 * i))
    in
    mux bk
      [
        mux2 (x.value ==:. 0) (uresize ba wide)
          (uresize (x.value *: bp) wide +: uresize ba wide);
        uresize (x.value *: ba) wide;
        zero wide (* divide, done in Div state *);
        of_digits (List.rev replaced) ~width:wide;
        of_digits (List.rev octal) ~width:wide;
        of_digits (List.rev (List.tl_exn ds)) ~width:wide;
      ]
  in

  let fits = r.value <=:. limit in
  let visited =
    let addr =
      mux2 (sm.is Clear) clr.value
        (mux2 (sm.is Start) (zero bits) (sel_bottom r.value bits))
    in
    (Ram.create ~collision_mode:Read_before_write ~size:(1 lsl bits)
       ~write_ports:
         [|
           {
             write_clock = domain.clock;
             write_address = addr;
             write_enable = sm.is Clear |: sm.is Start |: sm.is Check;
             write_data = ~:(sm.is Clear);
           };
         |]
       ~read_ports:
         [|
           { read_clock = domain.clock; read_address = addr; read_enable = vdd };
         |]
       ()).(0)
  in

  let fresh = sm.is Check &: ~:visited in
  let queue =
    (Ram.create ~collision_mode:Read_before_write ~size:(1 lsl bits)
       ~write_ports:
         [|
           {
             write_clock = domain.clock;
             write_address = tail.value;
             write_enable = sm.is Start |: fresh;
             write_data =
               mux2 (sm.is Start) (zero bits) (sel_bottom r.value bits);
           };
         |]
       ~read_ports:
         [|
           {
             read_clock = domain.clock;
             read_address = head.value;
             read_enable = vdd;
           };
         |]
       ()).(0)
  in

  let start_button =
    [
      in_button <--. 1;
      kind <--. Kind.append;
      a <--. 0;
      b <--. 0;
      pow <--. 1;
      digits <--. 0;
      arrow <--. 0;
      llen <--. 0;
      proc (Array.to_list (Array.map label ~f:(fun c -> c <--. 0)));
    ]
  in

  compile
    [
      sm.switch
        [
          ( Parse,
            [
              when_ input.valid
                [
                  last <-- input.last;
                  if_
                    (byte ==: of_char '[')
                    start_button
                    [
                      if_
                        (byte ==: of_char ']' &: in_button.value)
                        [
                          in_button <--. 0;
                          if_
                            (nb.value ==:. max_buttons)
                            [ error <--. 1 ]
                            [
                              proc
                                (List.init max_buttons ~f:(fun i ->
                                     when_ (nb.value ==:. i)
                                       [
                                         kinds.(i) <-- kind.value;
                                         avals.(i) <-- a.value;
                                         bvals.(i) <-- b.value;
                                         pows.(i) <-- pow.value;
                                       ]));
                              sm.set_next Send_button;
                            ];
                        ]
                        [
                          if_ in_button.value
                            [
                              proc
                                (Array.to_list
                                   (Array.mapi label ~f:(fun i c ->
                                        when_ (llen.value ==:. i) [ c <-- byte ])));
                              when_ (llen.value <:. label_len)
                                [ llen <-- llen.value +:. 1 ];
                              if_ is_digit
                                [
                                  if_ arrow.value
                                    [ b <-- sel_bottom byte 4 ]
                                    [
                                      a <-- sll a.value 3 +: sll a.value 1 +: d;
                                      pow <-- sll pow.value 3 +: sll pow.value 1;
                                      digits <-- digits.value +:. 1;
                                      when_ (digits.value ==:. 4)
                                        [ error <--. 1 ];
                                    ];
                                ]
                                [
                                  when_
                                    (byte ==: of_char '*')
                                    [ kind <--. Kind.mul ];
                                  when_
                                    (byte ==: of_char '/')
                                    [ kind <--. Kind.div ];
                                  when_
                                    (byte ==: of_char 'o')
                                    [ kind <--. Kind.oct ];
                                  when_
                                    (byte ==: of_char 'b')
                                    [ kind <--. Kind.bksp ];
                                  when_
                                    (byte ==: of_char '-')
                                    [ kind <--. Kind.replace; arrow <--. 1 ];
                                ];
                            ]
                            [
                              when_
                                (byte <>: of_char ' '
                                &: (byte <>: of_char '\n')
                                &: (byte <>: of_char '\r'))
                                [ error <--. 1 ];
                              when_ input.last [ clr <--. 0; sm.set_next Clear ];
                            ];
                        ];
                    ];
                ];
            ] );
          ( Send_button,
            [
              when_ event_ready
                [
                  nb <-- nb.value +:. 1;
                  if_ last.value
                    [ clr <--. 0; sm.set_next Clear ]
                    [ sm.set_next Parse ];
                ];
            ] );
          (* the visited bits aren't cleared by a reset *)
          ( Clear,
            [
              clr <-- clr.value +:. 1;
              when_ (clr.value ==:. (1 lsl bits) - 1) [ sm.set_next Start ];
            ] );
          (* 0 is there with no presses *)
          ( Start,
            [
              head <--. 0;
              tail <--. 1;
              level_end <--. 1;
              depth <--. 0;
              found <--. 1;
              bi <--. 15;
              x <--. 0;
              r <--. 0;
              sm.set_next Send;
            ] );
          ( Pop,
            [
              if_
                (head.value ==: tail.value)
                [ part1_done <--. 1; finished <--. 1; sm.set_next Done ]
                [
                  when_
                    (head.value ==: level_end.value)
                    [
                      level_end <-- tail.value;
                      when_ (depth.value <>:. 15)
                        [ depth <-- depth.value +:. 1 ];
                      when_ (depth.value ==:. 2) [ part1_done <--. 1 ];
                    ];
                  sm.set_next Load;
                ];
            ] );
          (Load, [ sm.set_next Conv ]);
          (Conv, [ x <-- queue; sm.set_next Digits ]);
          ( Digits,
            [ bcd <-- Aof.Decimal.of_binary x.value ~digits:4; sm.set_next Op ]
          );
          ( Op,
            [
              if_ (bk ==:. Kind.div)
                [
                  rem <--. 0;
                  quo <-- x.value;
                  step <--. 0;
                  if_ (ba ==:. 0)
                    [
                      error <--. 1; r <-- uresize x.value wide; sm.set_next Look;
                    ]
                    [ sm.set_next Div ];
                ]
                [ r <-- result; sm.set_next Look ];
            ] );
          (* shift and subtract *)
          ( Div,
            let shifted = sel_bottom rem.value (bits - 1) @: msb quo.value in
            let take = shifted >=: ba in
            [
              rem <-- mux2 take (shifted -: ba) shifted;
              quo <-- sel_bottom quo.value (bits - 1) @: take;
              step <-- step.value +:. 1;
              when_
                (step.value ==:. bits - 1)
                [
                  r <-- uresize (sel_bottom quo.value (bits - 1) @: take) wide;
                  sm.set_next Look;
                ];
            ] );
          ( Look,
            [
              if_ fits
                [ sm.set_next Check ]
                [
                  when_ ~:(part1_done.value) [ error <--. 1 ]; sm.set_next Next;
                ];
            ] );
          ( Check,
            [
              if_ ~:visited
                [
                  tail <-- tail.value +:. 1;
                  found <-- found.value +:. 1;
                  part2 <-- part2.value +: uresize r.value 32;
                  when_ ~:(part1_done.value)
                    [ part1 <-- part1.value +: uresize r.value 32 ];
                  sm.set_next Send;
                ]
                [ sm.set_next Next ];
            ] );
          ( Send,
            [
              when_ event_ready
                [
                  if_ (bi.value ==:. 15)
                    [ bi <--. 0; sm.set_next Pop ]
                    [ sm.set_next Next ];
                ];
            ] );
          ( Next,
            [
              if_
                (bi.value ==: nb.value -:. 1)
                [ bi <--. 0; head <-- head.value +:. 1; sm.set_next Pop ]
                [ bi <-- bi.value +:. 1; sm.set_next Op ];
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
        valid = sm.is Send_button |: sm.is Send;
        data =
          {
            Event.is_button = sm.is Send_button;
            index = mux2 (sm.is Send_button) nb.value bi.value;
            label = Array.map label ~f:(fun c -> c.value);
            from = x.value;
            value = sel_bottom r.value bits;
            depth =
              mux2
                (sm.is Start |: (bi.value ==:. 15))
                (zero 4)
                (mux2 (depth.value >=:. 14) (of_int ~width:4 15)
                   (depth.value +:. 1));
            found = found.value;
            part1 = part1.value;
            part2 = part2.value;
          };
      };
    part1 = answer part1_done.value part1.value;
    part2 = answer finished.value part2.value;
    error = error.value;
  }

(* visualiser: *)
let timing = Quartzite_drivers.Vga.Timing.vga_640x480_60
let grid_x = 114
let grid_y = 30
let key_row i = 12 + (3 * (i / 3))
let key_col i = 3 + (8 * (i % 3))

let key_rect i =
  let x = key_col i * 4 in
  let y = key_row i * 8 in
  (x - 3, y - 4, x + 27, y + 12)

(* the four display digits: top left corner, and the segments (a to g) as rectangles in a 15 x 24 digit *)
let digit_x k = 15 + (k * 21)
let digit_y = 36

let segments =
  [
    (0, 0, 15, 3);
    (12, 0, 15, 13);
    (12, 11, 15, 24);
    (0, 21, 15, 24);
    (0, 11, 3, 24);
    (0, 0, 3, 13);
    (0, 10, 15, 13);
  ]

(* which segments each digit lights *)
let seven = [ 0x3f; 0x06; 0x5b; 0x4f; 0x66; 0x6d; 0x7d; 0x07; 0x7f; 0x6f ]

let labels =
  [
    (0, 24, "    Day 5: Rhythmic Factory    ");
    (1, 2, "Part 1:");
    (1, 42, "Part 2:");
    (9, 3, "from");
    (26, 2, "presses");
    (27, 2, "found");
  ]

module Overlay = struct
  type 'a t = {
    digits : 'a; [@bits 16]
    lit : 'a; [@bits 4]
    keys : 'a; [@bits 4]
    show : 'a;
    cx : 'a; [@bits 9]
    cy : 'a; [@bits 8]
    text_row : 'a; [@bits 5]
    text_column : 'a; [@bits 7]
    text_char : 'a; [@bits 8]
    text_enable : 'a;
  }
  [@@deriving hardcaml]
end

module Vis_state = struct
  type t = Clear | Labels | Idle | Key | Cell_bcd | Cell | Convert | Text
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
  let n = v Aof.Screen.address_bits in
  let vbcd = v 16 in
  let shown = v 16 in
  let lit = v 4 in
  let keys = v 4 in
  let show = v 1 in
  let cx = v 9 in
  let cy = v 8 in
  let px = v 9 in
  let py = v 8 in
  let label_chars =
    List.concat_map labels ~f:(fun (row, col, s) ->
        String.to_list s |> List.mapi ~f:(fun i c -> (row, col + i, c)))
  in
  let step last next =
    [
      n <-- n.value +:. 1;
      when_ (n.value ==:. last) [ n <--. 0; sm.set_next next ];
    ]
  in
  (* the value's cell (row = top 2 digits, column = bottom 2) *)
  let two hi lo =
    uresize
      (of_digits
         [ Aof.Decimal.digit vbcd.value hi; Aof.Decimal.digit vbcd.value lo ]
         ~width:7)
      9
  in
  let cell_x = sll (two 1 0) 1 +:. grid_x in
  let cell_y = uresize (sll (two 3 2) 1 +:. grid_y) 8 in
  let bcd_busy = wire 1 in
  (* the numbers that will be text. part 1 (8 digits) and 2 (8), from (4), presses (2), found (5) *)
  let fields =
    [ (1, 10, 8); (1, 50, 8); (9, 8, 4); (26, 10, 2); (27, 10, 5) ]
  in
  let field_chars =
    List.concat_mapi fields ~f:(fun f (row, col, nd) ->
        List.init nd ~f:(fun i -> (f, row, col + i, nd - 1 - i)))
  in
  compile
    [
      sm.switch
        [
          (* the framebuffer isn't cleared by a reset so need to manually clear it *)
          ( Clear,
            [
              px <-- px.value +:. 1;
              when_
                (px.value ==:. Aof.Screen.width - 1)
                [
                  px <--. 0;
                  py <-- py.value +:. 1;
                  when_
                    (py.value ==:. Aof.Screen.height - 1)
                    [ py <--. 0; sm.set_next Labels ];
                ];
            ] );
          (Labels, step (List.length label_chars - 1) Idle);
          ( Idle,
            [
              when_ event.valid
                [
                  Event.Of_always.assign ev e;
                  if_ e.is_button [ sm.set_next Key ] [ sm.set_next Cell_bcd ];
                ];
            ] );
          ( Key,
            [
              proc (step (label_len - 1) Idle);
              when_ (n.value ==:. 0) [ keys <-- keys.value +:. 1 ];
            ] );
          ( Cell_bcd,
            [
              vbcd <-- Aof.Decimal.of_binary q.value ~digits:4; sm.set_next Cell;
            ] );
          (* 2 x 2 pixels *)
          ( Cell,
            [
              n <-- n.value +:. 1;
              when_ (n.value ==:. 3)
                [
                  n <--. 0;
                  shown <-- vbcd.value;
                  lit <-- q.index;
                  show <--. 1;
                  cx <-- cell_x;
                  cy <-- cell_y;
                  sm.set_next Convert;
                ];
            ] );
          ( Convert,
            [
              n <-- n.value +:. 1;
              when_
                (n.value <>:. 0 &: ~:bcd_busy)
                [ n <--. 0; sm.set_next Text ];
            ] );
          (Text, step (List.length field_chars - 1) Idle);
        ];
    ];
  let p1, busy1 =
    Aof.Bcd.create domain
      ~start:(sm.is Convert &: (n.value ==:. 0))
      ~value:q.part1
  in
  let p2, busy2 =
    Aof.Bcd.create domain
      ~start:(sm.is Convert &: (n.value ==:. 0))
      ~value:q.part2
  in
  bcd_busy <== (busy1 |: busy2);
  let write =
    let colour =
      mux2 (q.depth >:. depths - 1) (of_int ~width:4 depths) (q.depth +:. 1)
    in
    let grid_bg =
      px.value >=:. grid_x
      &: (px.value <:. grid_x + 200)
      &: (py.value >=:. grid_y)
      &: (py.value <:. grid_y + 200)
    in
    let address =
      mux2 (sm.is Clear)
        (Aof.Screen.address ~x:px.value ~y:py.value)
        (Aof.Screen.address
           ~x:(cell_x +: uresize (lsb n.value) 9)
           ~y:(cell_y +: uresize (select n.value 1 1) 8))
    in
    {
      Quartzite_drivers.Vga_framebuffer.Write.address = reg spec address;
      data =
        reg spec
          (mux2 (sm.is Clear)
             (mux2 grid_bg (of_int ~width:4 14) (zero 4))
             colour);
      enable = reg spec (sm.is Clear |: sm.is Cell);
    }
  in
  (* text *)
  let nd = reg spec n.value in
  let at_ row col c = concat_msb [ row; col; c ] in
  let label =
    mux nd
      (List.map label_chars ~f:(fun (row, col, c) ->
           at_ (of_int ~width:5 row) (of_int ~width:7 col) (of_char c)))
  in
  let key =
    let row =
      mux q.index
        (List.init 16 ~f:(fun i ->
             of_int ~width:5 (key_row (Int.min i (max_buttons - 1)))))
    in
    let col =
      mux q.index
        (List.init 16 ~f:(fun i ->
             of_int ~width:7 (key_col (Int.min i (max_buttons - 1)))))
    in
    let ch = mux nd (Array.to_list q.label) in
    at_ row (col +: uresize nd 7) (mux2 (ch ==:. 0) (of_char ' ') ch)
  in
  let field =
    let numbers =
      [
        concat_lsb (List.take p1 8);
        concat_lsb (List.take p2 8);
        uresize (Aof.Decimal.of_binary q.from ~digits:4) 32;
        uresize (Aof.Decimal.of_binary q.depth ~digits:2) 32;
        uresize (Aof.Decimal.of_binary q.found ~digits:5) 32;
      ]
      |> List.map ~f:(fun b -> reg spec b)
    in
    mux nd
      (List.map field_chars ~f:(fun (f, row, col, i) ->
           let nd = List.nth_exn [ 8; 8; 4; 2; 5 ] f in
           let chars =
             Aof.Decimal.chars (sel_bottom (List.nth_exn numbers f) (4 * nd))
           in
           at_ (of_int ~width:5 row) (of_int ~width:7 col)
             (List.nth_exn chars (nd - 1 - i))))
  in
  let text =
    reg spec
      (mux2
         (reg spec (sm.is Labels))
         label
         (mux2 (reg spec (sm.is Key)) key field))
  in
  let text_enable =
    reg spec (reg spec (sm.is Labels |: sm.is Key |: sm.is Text))
  in
  let state =
    Overlay.Of_signal.pack
      {
        Overlay.digits = shown.value;
        lit = lit.value;
        keys = keys.value;
        show = show.value;
        cx = cx.value;
        cy = cy.value;
        text_row = select text 19 15;
        text_column = select text 14 8;
        text_char = select text 7 0;
        text_enable;
      }
  in
  let create scope pixel_clock state =
    let o = Overlay.Of_signal.unpack state in
    let text =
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
        ~scroll:(zero 5)
    in
    let pspec =
      Quartzite.Domain.reg_spec
        (Quartzite_drivers.Vga.Pixel_clock.domain pixel_clock)
    in
    let face =
      Quartzite_drivers.Vga.Layer.build timing ~latency:1 ~f:(fun ~x ~y ->
          let frame s = reg pspec ~enable:(x ==:. 0 &: (y ==:. 0)) s in
          (* framebuffer pixels *)
          let fx = srl x 1 and fy = srl y 1 in
          let inside (x0, y0, x1, y1) =
            fx >=:. x0 &: (fx <:. x1) &: (fy >=:. y0) &: (fy <:. y1)
          in
          let colour c = of_int ~width:24 c in
          let digits = frame o.digits and lit = frame o.lit in
          (* leading zeros are "off" but the last digit always shows even if it's 0 *)
          let blank k =
            if k = 3 then gnd else sel_top digits (4 * (k + 1)) ==:. 0
          in
          let segment_on =
            List.init 4 ~f:(fun k ->
                let d = Aof.Decimal.digit digits (3 - k) in
                let pattern = mux d (List.map seven ~f:(of_int ~width:7)) in
                List.mapi segments ~f:(fun s (x0, y0, x1, y1) ->
                    let x0 = digit_x k + x0 and y0 = digit_y + y0 in
                    ( inside (x0, y0, digit_x k + x1, digit_y + y1),
                      bit pattern s &: ~:(blank k) ))
                |> List.fold ~init:(gnd, gnd) ~f:(fun (any, on) (hit, lit) ->
                    (any |: hit, on |: (hit &: lit))))
          in
          let seg_any =
            List.fold segment_on ~init:gnd ~f:(fun a (h, _) -> a |: h)
          in
          let seg_lit =
            List.fold segment_on ~init:gnd ~f:(fun a (_, l) -> a |: l)
          in
          let key i = inside (key_rect i) in
          let nkeys = frame o.keys in
          let key_any =
            List.fold
              (List.init max_buttons ~f:(fun i -> key i &: (nkeys >:. i)))
              ~init:gnd ~f:( |: )
          in
          let key_lit =
            mux lit
              (List.init 16 ~f:(fun i -> if i < max_buttons then key i else gnd))
          in
          let cell =
            let cx = frame o.cx and cy = frame o.cy in
            let near lo v =
              uresize v 10 +:. 2
              >=: uresize lo 10
              &: (uresize v 10 <: uresize lo 10 +:. 4)
            in
            frame o.show &: near cx fx &: near cy fy
            &: ~:(uresize fx 10 >=: uresize cx 10
                 &: (uresize fx 10 <: uresize cx 10 +:. 2)
                 &: (uresize fy 10 >=: uresize cy 10)
                 &: (uresize fy 10 <: uresize cy 10 +:. 2))
          in
          let panel = inside (4, 24, 108, 232) in
          let display = inside (10, 30, 102, 66) in
          let pick =
            List.fold_right
              [
                (cell, 0xffffff);
                (seg_lit, 0x66ff66);
                (seg_any, 0x143814);
                (display, 0x0a1a0a);
                (key_lit, 0xffaa00);
                (key_any, 0x444444);
                (panel, 0x262626);
              ]
              ~init:(colour 0)
              ~f:(fun (hit, c) acc -> mux2 hit (colour c) acc)
          in
          let opaque = cell |: panel in
          {
            Quartzite_drivers.Vga.Layer.colour =
              Vga.of_rgb24_signal (reg pspec pick);
            opaque = reg pspec opaque;
          })
    in
    [ text; face ]
  in
  { Aof.Day_intf.event_ready = sm.is Idle; write; layers = { state; create } }

let reference input =
  let buttons =
    String.split input ~on:'['
    |> List.filter_map ~f:(fun s ->
        String.lsplit2 s ~on:']' |> Option.map ~f:fst)
  in
  let press v b =
    let s = Int.to_string v in
    match b with
    | "oct" -> Int.of_string (Printf.sprintf "%o" v)
    | "bksp" -> v / 10
    | _ when Char.equal b.[0] '*' -> v * Int.of_string (String.drop_prefix b 1)
    | _ when Char.equal b.[0] '/' -> v / Int.of_string (String.drop_prefix b 1)
    | _ -> (
        match String.substr_index b ~pattern:"->" with
        | Some i ->
            let a = b.[i - 1] and c = b.[i + 2] in
            Int.of_string
              (String.map s ~f:(fun ch -> if Char.equal ch a then c else ch))
        | None -> if v = 0 then Int.of_string b else Int.of_string (s ^ b))
  in
  let seen = Hashtbl.create (module Int) in
  Hashtbl.set seen ~key:0 ~data:0;
  let q = Queue.of_list [ 0 ] in
  while not (Queue.is_empty q) do
    let v = Queue.dequeue_exn q in
    let d = Hashtbl.find_exn seen v in
    List.iter buttons ~f:(fun b ->
        let r = press v b in
        if r <= limit && not (Hashtbl.mem seen r) then (
          Hashtbl.set seen ~key:r ~data:(d + 1);
          Queue.enqueue q r))
  done;
  let sum f =
    Hashtbl.fold seen ~init:0 ~f:(fun ~key ~data acc ->
        if f data then acc + key else acc)
  in
  (Int64.of_int (sum (fun d -> d <= 3)), Int64.of_int (sum (fun _ -> true)))
