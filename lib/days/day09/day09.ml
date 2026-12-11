open! Base
open Hardcaml
open Signal
module Vga = Quartzite_de10_lite.De10_lite.Peripherals.Vga

let number = 9
let stride = 160
let max_rows = 160
let a_bits = 15
let rc_bits = 8
let all = 0x3f
let shape_chars = "|-F7LJ"
let costs = [ 2; 3; 5; 7; 11; 13 ]
let up = 0x31
let down = 0x0d
let left = 0x2a
let right = 0x16
let obstruction = 6
let unknown = 7
let palette = Array.create ~len:16 0

module Event = struct
  (* [kind] 
        0: a row of the board as read ([tiles], [width])
        1: tile [r],[c] is now known to be [shape]. [by_loop] if the loop rule settled it.
        2: part 1's answer is done
        3: both parts done *)
  type 'a t = {
    kind : 'a; [@bits 2]
    r : 'a; [@bits rc_bits]
    c : 'a; [@bits rc_bits]
    shape : 'a; [@bits 3]
    by_loop : 'a;
    tiles : 'a array; [@length stride] [@bits 3]
    width : 'a; [@bits rc_bits]
    part1 : 'a; [@bits 40]
    part2 : 'a; [@bits 40]
  }
  [@@deriving hardcaml]
end

module State = struct
  type t =
    | Parse
    | Prime
    | Sweep
    | Sweep_end
    | Scan_rd
    | Scan_chk
    | Walk_rd
    | Walk_chk
    | Fix_s
    | Fix_e
    | Pass_end
    | Done
  [@@deriving sexp_of, compare ~localize, enumerate]
end

let k6 x = of_int ~width:6 x
let has mask d = d &: k6 mask <>:. 0
let only_one d = d <>:. 0 &: (d &: d -:. 1 ==:. 0)

(* the shapes of [x] some neighbour on each side can agree to. A neighbour of 0 is obstruction/out of bounds *)
let narrow x ~u ~d ~l ~r =
  let side n ~mine ~theirs =
    let can_on = has theirs n in
    let can_off = n ==:. 0 |: (n &: k6 (all land lnot theirs) <>:. 0) in
    mux2 can_on (k6 mine) (zero 6)
    |: mux2 can_off (k6 (all land lnot mine)) (zero 6)
  in
  x
  &: side u ~mine:up ~theirs:down
  &: side d ~mine:down ~theirs:up
  &: side l ~mine:left ~theirs:right
  &: side r ~mine:right ~theirs:left

let certain x =
  List.map [ up; down; left; right ] ~f:(fun m ->
      x <>:. 0 &: (x &: k6 (all land lnot m) ==:. 0))

let code_of_onehot x =
  mux2 (x ==:. 0) (zero 3) (uresize (Signal.onehot_to_binary x) 3)

let solver _ (domain : Quartzite.Domain.t) ~(input : Aof.Input_stream.t)
    ~event_ready =
  let spec = Quartzite.Domain.reg_spec domain in
  let open Always in
  let sm = State_machine.create (module State) spec in
  let v w = Variable.reg spec ~width:w in
  let byte = input.byte in

  (* parsing *)
  let row = v rc_bits in
  let col = v rc_bits in
  let width = v rc_bits in
  let row_base = v a_bits in
  let tiles = Array.init stride ~f:(fun _ -> v 3) in
  let total = v a_bits in
  let last = v 1 in

  (* event *)
  let pending = v 1 in
  let ev_kind = v 2 in
  let ev_r = v rc_bits in
  let ev_c = v rc_bits in
  let ev_shape = v 3 in
  let ev_loop = v 1 in

  (* sweeps *)
  let n_cells = v a_bits in
  let j = v (a_bits + 1) in
  let raddr = v a_bits in
  let cr = v rc_bits in
  let cc = v rc_bits in
  let changed = v 1 in
  let score = v 40 in
  let unknowns = v a_bits in
  let part1 = v 40 in
  let part1_done = v 1 in
  let part2 = v 40 in

  (* loop pass *)
  let s = v a_bits in
  let sr = v rc_bits in
  let sc = v rc_bits in
  let sd = v 6 in
  let pos = v a_bits in
  let pr = v rc_bits in
  let pc = v rc_bits in
  let came = v 4 in
  let len = v a_bits in
  let ed = v 6 in
  let loop_changed = v 1 in
  let error = v 1 in
  let finished = v 1 in

  (* event goes out from [pending] *)
  let advance = ~:(pending.value) |: event_ready in
  let din = wire 6 in
  (* a sweep only moves on when there's room *)
  let sweep_on = sm.is Sweep in

  (* shift register: tap 0 is the newest tile in, [stride] the one being worked on *)
  let centre_new = wire 6 in
  let srs = Array.init ((2 * stride) + 1) ~f:(fun _ -> wire 6) in
  Array.iteri srs ~f:(fun t w ->
      w
      <== reg spec ~enable:(sweep_on &: advance)
            (if t = 0 then din
             else if t = stride + 1 then centre_new
             else srs.(t - 1)));
  let k_valid =
    j.value >=:. stride + 1
    &: (j.value <: uresize n_cells.value (a_bits + 1) +:. (stride + 1))
  in
  let centre = srs.(stride) in
  let u = mux2 (cr.value ==:. 0) (zero 6) srs.(2 * stride) in
  let l = mux2 (cc.value ==:. 0) (zero 6) srs.(stride + 1) in
  let rt = srs.(stride - 1) in
  let dn = srs.(0) in
  let narrowed = narrow centre ~u ~d:dn ~l ~r:rt in
  let works = k_valid &: (centre <>:. 0) in

  let stuck = works &: (narrowed ==:. 0) in
  centre_new <== mux2 (works &: ~:stuck) narrowed centre;
  let became_known =
    works &: ~:stuck &: ~:(only_one centre) &: only_one narrowed
  in
  let cost =
    mux (code_of_onehot narrowed) (List.map costs ~f:(of_int ~width:4))
  in
  let factor =
    uresize (uresize cc.value 18 *: of_int ~width:10 1000) 22
    +: uresize cr.value 22 +:. 1
  in

  (* domain RAM *)
  let ram_w_addr = wire a_bits and ram_w_data = wire 6 and ram_w_en = wire 1 in
  let ram_r_addr = wire a_bits in
  let ram =
    (Ram.create ~collision_mode:Read_before_write ~size:(1 lsl a_bits)
       ~write_ports:
         [|
           {
             write_clock = domain.clock;
             write_address = ram_w_addr;
             write_enable = ram_w_en;
             write_data = ram_w_data;
           };
         |]
       ~read_ports:
         [|
           {
             read_clock = domain.clock;
             read_address = ram_r_addr;
             read_enable = vdd;
           };
         |]
       ()).(0)
  in

  din <== mux2 (raddr.value <: n_cells.value) ram (zero 6);

  (* parse *)
  let is_nl = byte ==: of_char '\n' in
  let shape_hit = List.init 6 ~f:(fun i -> byte ==: of_char shape_chars.[i]) in
  let is_shape = reduce ~f:( |: ) shape_hit in
  let is_tile = is_shape |: (byte ==: of_char '#') |: (byte ==: of_char '.') in
  let tile_dom =
    mux2
      (byte ==: of_char '#')
      (zero 6)
      (mux2 (byte ==: of_char '.') (k6 all) (concat_lsb shape_hit))
  in
  let tile_code =
    mux2
      (byte ==: of_char '#')
      (of_int ~width:3 obstruction)
      (mux2
         (byte ==: of_char '.')
         (of_int ~width:3 unknown)
         (code_of_onehot (concat_lsb shape_hit)))
  in
  let parse_write =
    sm.is Parse &: input.valid &: is_tile &: (col.value <:. stride - 1)
  in

  (* loop pass *)
  let walk_d = ram in
  let cert = concat_lsb (certain walk_d) in
  let steps = [ (-stride, -1, 0); (stride, 1, 0); (-1, 0, -1); (1, 0, 1) ] in
  let step_by dir f =
    mux
      (Signal.onehot_to_binary dir)
      (List.map steps ~f:(fun (da, dr, dc) -> f da dr dc))
  in
  let opposite d = concat_lsb [ bit d 1; bit d 0; bit d 3; bit d 2 ] in
  let walk_next = cert &: ~:(opposite came.value) in
  let masks = [ up; down; left; right ] in
  let mask_of dir = mux (Signal.onehot_to_binary dir) (List.map masks ~f:k6) in

  (* where E is from S, if next to it *)
  let diff = pos.value -: s.value in
  let towards =
    concat_lsb
      [
        diff ==: of_int ~width:a_bits (-stride);
        diff ==:. stride;
        diff ==: of_int ~width:a_bits (-1);
        diff ==:. 1;
      ]
  in
  let fix_s = sd.value &: ~:(mask_of towards) in
  let fix_e = ed.value &: ~:(mask_of (opposite towards)) in
  let send kind ~r ~c ~shape ~loop =
    [
      pending <--. 1;
      ev_kind <--. kind;
      ev_r <-- r;
      ev_c <-- c;
      ev_shape <-- shape;
      ev_loop <-- loop;
    ]
  in
  let start_sweep =
    [
      j <--. 0;
      changed <--. 0;
      score <--. 0;
      unknowns <--. 0;
      cr <--. 0;
      cc <--. 0;
      sm.set_next Prime;
    ]
  in
  let next_scan =
    [
      s <-- s.value +:. 1;
      if_
        (sc.value ==:. stride - 1)
        [ sc <--. 0; sr <-- sr.value +:. 1 ]
        [ sc <-- sc.value +:. 1 ];
      if_
        (s.value ==: n_cells.value -:. 1)
        [ sm.set_next Pass_end ]
        [ sm.set_next Scan_rd ];
    ]
  in
  ram_w_addr
  <== mux sm.current
        (List.map State.all ~f:(function
          | State.Parse -> row_base.value +: uresize col.value a_bits
          | Fix_s -> s.value
          | Fix_e -> pos.value
          | _ -> uresize (j.value -:. (stride + 1)) a_bits));
  ram_w_data
  <== mux2 (sm.is Parse) tile_dom
        (mux2 (sm.is Fix_s) fix_s (mux2 (sm.is Fix_e) fix_e narrowed));
  ram_w_en
  <== (parse_write
      |: (sm.is Sweep &: advance &: works &: ~:stuck &: (narrowed <>: centre))
      |: (sm.is Fix_s |: sm.is Fix_e &: ~:(pending.value)));

  (* sweep reads ahead *)
  let next_raddr =
    mux2 (sm.is Prime) (zero a_bits)
      (mux2 advance (raddr.value +:. 1) raddr.value)
  in
  ram_r_addr
  <== mux2
        (sm.is Prime |: sm.is Sweep)
        next_raddr
        (mux2 (sm.is Scan_rd |: sm.is Scan_chk) s.value pos.value);

  compile
    [
      when_ event_ready [ pending <--. 0 ];
      sm.switch
        [
          ( Parse,
            [
              when_
                (input.valid &: ~:(pending.value))
                [
                  last <-- input.last;
                  when_ is_tile
                    [
                      proc
                        (Array.to_list
                           (Array.mapi tiles ~f:(fun i t ->
                                when_ (col.value ==:. i) [ t <-- tile_code ])));
                      col <-- col.value +:. 1;
                      when_ (col.value >=:. stride - 1) [ error <--. 1 ];
                      when_
                        (byte <>: of_char '#')
                        [ total <-- total.value +:. 1 ];
                    ];
                  when_
                    (~:is_tile &: ~:is_nl &: (byte <>: of_char '\r'))
                    [ error <--. 1 ];
                  (* the end of a row (if there was one) *)
                  (let ends =
                     is_nl |: input.last &: (col.value <>:. 0 |: is_tile)
                   in
                   let w = col.value +: uresize is_tile rc_bits in
                   when_ ends
                     [
                       if_ (row.value ==:. 0)
                         [ width <-- w ]
                         [ when_ (w <>: width.value) [ error <--. 1 ] ];
                       proc
                         (send 0 ~r:row.value ~c:(zero rc_bits) ~shape:(zero 3)
                            ~loop:gnd);
                       ev_c <-- w;
                       row <-- row.value +:. 1;
                       row_base <-- row_base.value +:. stride;
                       col <--. 0;
                       when_ (row.value ==:. max_rows - 1) [ error <--. 1 ];
                     ]);
                  when_ input.last
                    [ n_cells <-- row_base.value +:. stride; proc start_sweep ];
                ];
            ] );
          ( Prime,
            [
              raddr <-- next_raddr;
              when_ ~:(pending.value) [ sm.set_next Sweep ];
            ] );
          ( Sweep,
            [
              when_ advance
                [
                  raddr <-- next_raddr;
                  j <-- j.value +:. 1;
                  when_ k_valid
                    [
                      if_
                        (cc.value ==:. stride - 1)
                        [ cc <--. 0; cr <-- cr.value +:. 1 ]
                        [ cc <-- cc.value +:. 1 ];
                      when_ stuck [ error <--. 1 ];
                      when_
                        (works &: ~:stuck &: (narrowed <>: centre))
                        [ changed <--. 1 ];
                      when_
                        (works &: only_one centre_new)
                        [ score <-- score.value +: uresize (cost *: factor) 40 ];
                      when_
                        (works &: ~:(only_one centre_new))
                        [ unknowns <-- unknowns.value +:. 1 ];
                      when_ became_known
                        (send 1 ~r:cr.value ~c:cc.value
                           ~shape:(code_of_onehot narrowed)
                           ~loop:part1_done.value);
                    ];
                  when_
                    (j.value ==: uresize n_cells.value (a_bits + 1) +:. stride)
                    [ sm.set_next Sweep_end ];
                ];
            ] );
          ( Sweep_end,
            [
              when_ ~:(pending.value)
                [
                  if_ changed.value start_sweep
                    [
                      part2 <-- score.value;
                      if_ part1_done.value
                        [
                          s <--. 0;
                          sr <--. 0;
                          sc <--. 0;
                          loop_changed <--. 0;
                          sm.set_next Scan_rd;
                        ]
                        [
                          part1 <-- score.value;
                          part1_done <--. 1;
                          proc
                            (send 2 ~r:(zero rc_bits) ~c:(zero rc_bits)
                               ~shape:(zero 3) ~loop:gnd);
                          s <--. 0;
                          sr <--. 0;
                          sc <--. 0;
                          loop_changed <--. 0;
                          sm.set_next Scan_rd;
                        ];
                    ];
                ];
            ] );
          (Scan_rd, [ sm.set_next Scan_chk ]);
          (* loose end -> exactly one connection is certain *)
          ( Scan_chk,
            [
              if_
                (walk_d <>:. 0 &: only_one cert)
                [
                  sd <-- walk_d;
                  came <-- cert;
                  pos
                  <-- s.value
                      +: step_by cert (fun da _ _ -> of_int ~width:a_bits da);
                  pr
                  <-- sr.value
                      +: step_by cert (fun _ dr _ -> of_int ~width:rc_bits dr);
                  pc
                  <-- sc.value
                      +: step_by cert (fun _ _ dc -> of_int ~width:rc_bits dc);
                  len <--. 1;
                  sm.set_next Walk_rd;
                ]
                next_scan;
            ] );
          (Walk_rd, [ sm.set_next Walk_chk ]);
          ( Walk_chk,
            [
              len <-- len.value +:. 1;
              if_
                (only_one cert |: (cert ==:. 0))
                [
                  (* other end. Next to S, and not the whole board? *)
                  ed <-- walk_d;
                  if_
                    (towards <>:. 0
                    &: (len.value +:. 1 <: total.value)
                    &: (sd.value &: mask_of towards <>:. 0))
                    [ sm.set_next Fix_s ]
                    next_scan;
                ]
                [
                  if_
                    (pos.value ==: s.value |: (len.value ==: n_cells.value))
                    next_scan
                    [
                      came <-- walk_next;
                      pos
                      <-- pos.value
                          +: step_by walk_next (fun da _ _ ->
                              of_int ~width:a_bits da);
                      pr
                      <-- pr.value
                          +: step_by walk_next (fun _ dr _ ->
                              of_int ~width:rc_bits dr);
                      pc
                      <-- pc.value
                          +: step_by walk_next (fun _ _ dc ->
                              of_int ~width:rc_bits dc);
                      sm.set_next Walk_rd;
                    ];
                ];
            ] );
          (* rule out the connection between the ends: S first, then E *)
          ( Fix_s,
            [
              when_ ~:(pending.value)
                [
                  loop_changed <--. 1;
                  sd <-- fix_s;
                  when_
                    (only_one fix_s &: ~:(only_one sd.value))
                    (send 1 ~r:sr.value ~c:sc.value
                       ~shape:(code_of_onehot fix_s) ~loop:vdd);
                  sm.set_next Fix_e;
                ];
            ] );
          ( Fix_e,
            [
              when_ ~:(pending.value)
                [
                  when_
                    (only_one fix_e &: ~:(only_one ed.value))
                    (send 1 ~r:pr.value ~c:pc.value
                       ~shape:(code_of_onehot fix_e) ~loop:vdd);
                  proc next_scan;
                ];
            ] );
          ( Pass_end,
            [
              when_ ~:(pending.value)
                [
                  if_ loop_changed.value start_sweep
                    [
                      when_ (unknowns.value <>:. 0) [ error <--. 1 ];
                      proc
                        (send 3 ~r:(zero rc_bits) ~c:(zero rc_bits)
                           ~shape:(zero 3) ~loop:gnd);
                      finished <--. 1;
                      sm.set_next Done;
                    ];
                ];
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
            r = ev_r.value;
            c = ev_c.value;
            shape = ev_shape.value;
            by_loop = ev_loop.value;
            tiles = Array.map tiles ~f:(fun t -> t.value);
            width = width.value;
            part1 = part1.value;
            part2 = part2.value;
          };
      };
    part1 = answer part1_done.value part1.value;
    part2 = answer finished.value part2.value;
    error = error.value;
  }

let timing = Quartzite_drivers.Vga.Timing.vga_640x480_60
let board_x = 110
let board_y = 40
let board_px = (3 * max_rows) - 60 (* 420: enough for 140 rows *)
let tile_bits = 5
let given = 1
let narrowing = 2
let loop_rule = 3

let labels =
  [
    (0, 27, "    Day 9: Peaceful Parlor    ");
    (1, 2, "Part 1:");
    (1, 42, "Part 2:");
    ( 29,
      6,
      "grey: given   green: deduced   orange: loop rule   red: obstruction" );
  ]

module Overlay = struct
  type 'a t = {
    tw_addr : 'a; [@bits a_bits]
    tw_data : 'a; [@bits tile_bits]
    tw_en : 'a;
    text_row : 'a; [@bits 5]
    text_column : 'a; [@bits 7]
    text_char : 'a; [@bits 8]
    text_enable : 'a;
  }
  [@@deriving hardcaml]
end

module Vis_state = struct
  type t = Clear | Labels | Idle | Row | Known | Convert | Answers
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
  let n = v 16 in
  let label_chars =
    List.concat_map labels ~f:(fun (r, c, s) ->
        String.to_list s |> List.mapi ~f:(fun i ch -> (r, c + i, ch)))
  in
  let step last next =
    [
      n <-- n.value +:. 1;
      when_ (n.value ==:. last) [ n <--. 0; sm.set_next next ];
    ]
  in
  let bcd_busy = wire 1 in
  compile
    [
      sm.switch
        [
          (Clear, step ((1 lsl a_bits) - 1) Labels);
          (Labels, step (List.length label_chars - 1) Idle);
          ( Idle,
            [
              when_ event.valid
                [
                  Event.Of_always.assign ev e;
                  n <--. 0;
                  if_ (e.kind ==:. 0)
                    [ sm.set_next Row ]
                    [
                      if_ (e.kind ==:. 1)
                        [ sm.set_next Known ]
                        [ sm.set_next Convert ];
                    ];
                ];
            ] );
          (Row, step (stride - 1) Idle);
          (Known, [ sm.set_next Idle ]);
          ( Convert,
            [
              n <-- n.value +:. 1;
              when_
                (n.value <>:. 0 &: ~:bcd_busy)
                [ n <--. 0; sm.set_next Answers ];
            ] );
          (Answers, step 21 Idle);
        ];
    ];
  let digits1, b1 =
    Aof.Bcd.create domain
      ~start:(sm.is Convert &: (n.value ==:. 0))
      ~value:q.part1
  in
  (* part 2's register holds the running sum until the end *)
  let digits2, b2 =
    Aof.Bcd.create domain
      ~start:(sm.is Convert &: (n.value ==:. 0))
      ~value:(mux2 (q.kind ==:. 3) q.part2 (zero 40))
  in
  bcd_busy <== (b1 |: b2);
  let base r = sll (uresize r a_bits) 7 +: sll (uresize r a_bits) 5 in
  let col = sel_bottom n.value rc_bits in
  let tw_addr =
    mux2 (sm.is Clear)
      (sel_bottom n.value a_bits)
      (mux2 (sm.is Row)
         (base q.r +: uresize col a_bits)
         (base q.r +: uresize q.c a_bits))
  in
  let tw_data =
    mux2 (sm.is Clear) (zero tile_bits)
      (mux2 (sm.is Row)
         (mux2 (col <: q.width)
            (of_int ~width:2 given @: mux col (Array.to_list q.tiles))
            (zero tile_bits))
         (mux2 q.by_loop (of_int ~width:2 loop_rule) (of_int ~width:2 narrowing)
         @: q.shape))
  in
  let tw_en = sm.is Clear |: sm.is Row |: sm.is Known in
  (* text *)
  let nd = reg spec n.value in
  let at_ row col c =
    concat_msb [ of_int ~width:5 row; of_int ~width:7 col; c ]
  in
  let label =
    mux nd (List.map label_chars ~f:(fun (r, c, ch) -> at_ r c (of_char ch)))
  in
  let answers =
    let chars ds = Aof.Decimal.chars (concat_lsb (List.take ds 11)) in
    mux nd
      (List.mapi (chars digits1) ~f:(fun i c -> at_ 1 (10 + i) c)
      @ List.mapi (chars digits2) ~f:(fun i c -> at_ 1 (50 + i) c))
  in
  let text = reg spec (mux2 (reg spec (sm.is Labels)) label answers) in
  let text_enable = reg spec (reg spec (sm.is Labels |: sm.is Answers)) in
  let state =
    Overlay.Of_signal.pack
      {
        Overlay.tw_addr = reg spec tw_addr;
        tw_data = reg spec tw_data;
        tw_en = reg spec tw_en;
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
    let pdomain = Quartzite_drivers.Vga.Pixel_clock.domain pixel_clock in
    let pspec = Quartzite.Domain.reg_spec pdomain in
    let board =
      Quartzite_drivers.Vga.Layer.build timing ~latency:2 ~f:(fun ~x ~y ->
          let bx = uresize x 11 -:. board_x and by = uresize y 11 -:. board_y in
          let inside =
            x >=:. board_x
            &: (x <:. board_x + board_px)
            &: (y >=:. board_y)
            &: (y <:. board_y + board_px)
          in
          (* x / 3 as x * 683 >> 11, which is exact as needed for anything on a 640 pixel line *)
          let third v =
            uresize (srl (uresize v 21 *: of_int ~width:10 683) 11) rc_bits
          in
          let tx = third bx and ty = third by in
          let sub v t =
            sel_bottom
              (uresize v 11
              -: (uresize t 11 *: of_int ~width:2 3 |> fun p -> uresize p 11))
              2
          in
          let tile =
            (Ram.create ~collision_mode:Read_before_write ~size:(1 lsl a_bits)
               ~write_ports:
                 [|
                   {
                     write_clock = domain.clock;
                     write_address = o.tw_addr;
                     write_enable = o.tw_en;
                     write_data = o.tw_data;
                   };
                 |]
               ~read_ports:
                 [|
                   {
                     read_clock = pdomain.clock;
                     read_address = base ty +: uresize tx a_bits;
                     read_enable = vdd;
                   };
                 |]
               ()).(0)
          in

          let sx = reg pspec (sub bx tx)
          and sy = reg pspec (sub by ty)
          and inside = reg pspec inside in
          let cls = sel_top tile 2 and code = sel_bottom tile 3 in
          let at a b = sx ==:. a &: (sy ==:. b) in
          let arm m =
            mux code
              (List.init 8 ~f:(fun i ->
                   if i < 6 && (m lsr i) land 1 = 1 then vdd else gnd))
          in
          let shape_px =
            at 1 1
            |: (at 1 0 &: arm up)
            |: (at 1 2 &: arm down)
            |: (at 0 1 &: arm left)
            |: (at 2 1 &: arm right)
          in
          let lit = code <:. 6 &: shape_px in
          let block = code ==:. obstruction in
          let dot = code ==:. unknown &: at 1 1 in
          let colour =
            mux2 block
              (of_int ~width:24 0x6a1a1a)
              (mux2 dot
                 (of_int ~width:24 0x444444)
                 (mux cls
                    (List.map
                       [ 0; 0xaaaaaa; 0x55ff55; 0xffaa00 ]
                       ~f:(of_int ~width:24))))
          in
          {
            Quartzite_drivers.Vga.Layer.colour =
              Vga.of_rgb24_signal (reg pspec colour);
            opaque = reg pspec (inside &: (cls <>:. 0) &: (lit |: block |: dot));
          })
    in
    [ text; board ]
  in
  {
    Aof.Day_intf.event_ready = sm.is Idle;
    write = Aof.Screen.no_write;
    layers = { state; create };
  }

let reference _x = (Int64.of_int 0, Int64.of_int 0)
