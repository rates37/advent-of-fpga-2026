open! Base
open Hardcaml
open Signal
module Vga = Quartzite_de10_lite.De10_lite.Peripherals.Vga

let number = 3
let max_size = 160
let bits = 8

let palette =
  Array.init 16 ~f:(fun i ->
      match i with
      | 1 -> 0x222222
      | 2 -> 0x226622
      | 3 -> 0xffff55
      | 4 -> 0x55aaff
      | _ -> 0)

module Event = struct
  type 'a t = {
    is_row : 'a;
    width : 'a; [@bits bits]
    height : 'a; [@bits bits]
    r : 'a; [@bits bits]
    dx : 'a; [@bits bits]
    dy : 'a; [@bits bits]
    cells : 'a; [@bits max_size]
    part1 : 'a; [@bits 32]
    part2 : 'a; [@bits 32]
  }
  [@@deriving hardcaml]
end

module State = struct
  type t =
    | Parse
    | Show_read
    | Show
    | Read
    | Shift
    | Count
    | Step
    | Send
    | Done
  [@@deriving sexp_of, compare ~localize, enumerate]
end

let solver _ (domain : Quartzite.Domain.t) ~(input : Aof.Input_stream.t)
    ~event_ready =
  let spec = Quartzite.Domain.reg_spec domain in
  let open Always in
  let sm = State_machine.create (module State) spec in
  let v w = Variable.reg spec ~width:w in
  let row = v max_size in
  let col = v bits in
  let width = v bits in
  let height = v bits in
  let r = v bits in
  let s = v bits in
  let dx = v bits in
  let cells = v max_size in
  let found = v bits in
  let part1 = v 32 in
  let part2 = v 32 in
  let error = v 1 in
  let finished = v 1 in
  let byte = input.byte in
  let tree = byte ==: of_char '#' in
  let is_cell = tree |: (byte ==: of_char '.') in
  let is_newline = byte ==: of_char '\n' in

  (* row including this current byte *)
  let row_now =
    row.value
    |: mux2 tree (uresize (binary_to_onehot col.value) max_size) (zero max_size)
  in
  let col_now = col.value +: uresize is_cell bits in
  let end_of_row =
    input.valid &: (is_newline |: input.last) &: (col_now <>:. 0)
  in
  let dy = s.value -: dx.value in

  (* four copies of the map (one per corner) so all rows come out together *)
  let rows =
    List.map
      [ r.value; r.value +: dy; r.value +: s.value; r.value +: dx.value ]
      ~f:(fun a ->
        let a = mux2 (sm.is Parse) height.value a in
        (Ram.create ~collision_mode:Read_before_write ~size:max_size
           ~write_ports:
             [|
               {
                 write_clock = domain.clock;
                 write_address = a;
                 write_enable = end_of_row;
                 write_data = row_now;
               };
             |]
           ~read_ports:
             [|
               {
                 read_clock = domain.clock;
                 read_address = a;
                 read_enable = vdd;
               };
             |]
           ()).(0))
  in

  (* shapes go up to s = dx + dy = limit (keeps squares on map) *)
  let limit =
    let below = height.value -: r.value -:. 1 in
    mux2 (below <: width.value) below (width.value -:. 1)
  in
  let shifted =
    List.map2_exn rows
      [ dy; s.value; dx.value; zero bits ]
      ~f:(fun q by -> reg spec (log_shift srl q by))
  in
  let next =
    [
      if_ (dx.value <: s.value)
        [ dx <-- dx.value +:. 1 ]
        [
          dx <--. 1;
          if_ (s.value <: limit)
            [ s <-- s.value +:. 1 ]
            [ s <--. 1; r <-- r.value +:. 1 ];
        ];
      sm.set_next Read;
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
                  row <-- row_now;
                  col <-- col_now;
                  when_ (col_now >:. max_size) [ error <--. 1 ];
                  when_ end_of_row
                    [
                      row <--. 0;
                      col <--. 0;
                      height <-- height.value +:. 1;
                      if_ (height.value ==:. 0)
                        [ width <-- col_now ]
                        [ when_ (col_now <>: width.value) [ error <--. 1 ] ];
                    ];
                  when_ input.last [ r <--. 0; sm.set_next Show_read ];
                ];
            ] );
          (Show_read, [ sm.set_next Show ]);
          ( Show,
            [
              when_ event_ready
                [
                  r <-- r.value +:. 1;
                  if_
                    (r.value ==: height.value -:. 1)
                    [ r <--. 0; s <--. 1; dx <--. 1; sm.set_next Read ]
                    [ sm.set_next Show_read ];
                ];
            ] );
          ( Read,
            [
              if_
                (r.value >=: height.value |: (s.value >: limit))
                [ finished <--. 1; sm.set_next Done ]
                [ sm.set_next Shift ];
            ] );
          (Shift, [ sm.set_next Count ]);
          ( Count,
            [ cells <-- List.reduce_exn shifted ~f:( &: ); sm.set_next Step ] );
          ( Step,
            [
              found <-- uresize (popcount cells.value) bits;
              part2 <-- part2.value +: uresize (popcount cells.value) 32;
              when_ (dy ==:. 0)
                [ part1 <-- part1.value +: uresize (popcount cells.value) 32 ];
              if_ (cells.value <>:. 0) [ sm.set_next Send ] next;
            ] );
          (Send, [ when_ event_ready next ]);
          (Done, []);
        ];
    ];
  let answer value =
    {
      Aof.Day_intf.valid = reg spec finished.value;
      value = reg spec (uresize value 64);
      point = None;
    }
  in
  {
    Aof.Day_intf.input_ready = sm.is Parse;
    event =
      {
        valid = sm.is Show |: sm.is Send;
        data =
          {
            Event.is_row = sm.is Show;
            width = width.value;
            height = height.value;
            r = r.value;
            dx = dx.value;
            dy;
            cells = mux2 (sm.is Show) (List.hd_exn rows) cells.value;
            part1 = part1.value;
            part2 = part2.value;
          };
      };
    part1 = answer part1.value;
    part2 = answer part2.value;
    error = error.value;
  }

let timing = Quartzite_drivers.Vga.Timing.vga_640x480_60
let map_top = 20
let map_height = Aof.Screen.height - map_top

let labels =
  [
    (0, 26, "    Day 3: Foggy Forest    "); (1, 6, "Part 1:"); (1, 46, "Part 2:");
  ]

module Overlay = struct
  type 'a t = {
    show : 'a;
    k : 'a; [@bits 5]
    xs : 'a array; [@length 4] [@bits 9]
    ys : 'a array; [@length 4] [@bits 8]
    text_row : 'a; [@bits 5]
    text_column : 'a; [@bits 7]
    text_char : 'a; [@bits 8]
    text_enable : 'a;
  }
  [@@deriving hardcaml]
end

module Vis_state = struct
  type t = Clear | Labels | Convert | Answers | Idle | Row | Hits
  [@@deriving sexp_of, compare ~localize, enumerate]
end

let visualiser _ (domain : Quartzite.Domain.t)
    ~(event : Signal.t Event.t Aof.Stream.t) ~frame_tick:_ =
  let spec = Quartzite.Domain.reg_spec domain in
  let open Always in
  let sm = State_machine.create (module Vis_state) spec in
  let v w = Variable.reg spec ~width:w in
  let e = event.data in
  let n = v Aof.Screen.address_bits in
  let ev = Event.Of_always.reg spec in
  let k = v 5 in
  let x0 = v 9 in
  let y0 = v 8 in
  let c = v bits in
  let j = v 2 in
  let px = v 4 in
  let py = v 4 in
  let show = v 1 in
  let xs = Array.init 4 ~f:(fun _ -> v 9) in
  let ys = Array.init 4 ~f:(fun _ -> v 8) in
  let q = Event.Of_always.value ev in

  let new_k =
    List.fold (List.range 1 17) ~init:(of_int ~width:5 1) ~f:(fun acc k ->
        mux2
          (e.width <=:. Aof.Screen.width / k &: (e.height <=:. map_height / k))
          (of_int ~width:5 k) acc)
  in
  let size w = uresize (w *: new_k) 10 in
  let bit = mux c.value (bits_lsb q.cells) in
  let s = q.dx +: q.dy in
  let corner l = mux j.value l in
  let row =
    mux2 (sm.is Row) q.r (corner [ q.r; q.r +: q.dy; q.r +: s; q.r +: q.dx ])
  in
  let column =
    mux2 (sm.is Row) c.value
      (corner [ c.value +: q.dy; c.value +: s; c.value +: q.dx; c.value ])
  in
  let cell_x = uresize x0.value 9 +: uresize (column *: k.value) 9 in
  let cell_y = uresize y0.value 8 +: uresize (row *: k.value) 8 in
  let last_px = px.value ==: uresize (k.value -:. 1) 4 in
  let last_py = py.value ==: uresize (k.value -:. 1) 4 in
  let last_c = c.value ==: q.width -:. 1 in
  let n_label =
    List.length (List.concat_map labels ~f:(fun (_, _, s) -> String.to_list s))
  in
  let bcd_busy = wire 1 in
  let step last next =
    [
      n <-- n.value +:. 1;
      when_ (n.value ==:. last) [ n <--. 0; sm.set_next next ];
    ]
  in
  let pixels after =
    [
      px <-- px.value +:. 1;
      when_ last_px
        [
          px <--. 0;
          py <-- py.value +:. 1;
          when_ last_py [ py <--. 0; proc after ];
        ];
    ]
  in
  let next_column =
    [ c <-- c.value +:. 1; when_ last_c [ c <--. 0; sm.set_next Convert ] ]
  in

  compile
    [
      sm.switch
        [
          (Clear, step ((Aof.Screen.width * Aof.Screen.height) - 1) Labels);
          (Labels, step (n_label - 1) Convert);
          ( Convert,
            [
              n <-- n.value +:. 1;
              when_
                (n.value <>:. 0 &: ~:bcd_busy)
                [ n <--. 0; sm.set_next Answers ];
            ] );
          (Answers, step 19 Idle);
          ( Idle,
            [
              when_ event.valid
                [
                  Event.Of_always.assign ev e;
                  k <-- new_k;
                  x0
                  <-- uresize
                        (srl
                           (of_int ~width:10 Aof.Screen.width -: size e.width)
                           1)
                        9;
                  y0
                  <-- uresize
                        (of_int ~width:10 map_top
                        +: srl (of_int ~width:10 map_height -: size e.height) 1
                        )
                        8;
                  if_ e.is_row [ sm.set_next Row ] [ sm.set_next Hits ];
                ];
            ] );
          ( Row,
            pixels
              [
                c <-- c.value +:. 1; when_ last_c [ c <--. 0; sm.set_next Idle ];
              ] );
          ( Hits,
            [
              if_ bit
                [
                  show <--. 1;
                  proc
                    (List.init 4 ~f:(fun i ->
                         when_
                           (j.value ==:. i &: (px.value ==:. 0)
                          &: (py.value ==:. 0))
                           [ xs.(i) <-- cell_x; ys.(i) <-- cell_y ]));
                  proc
                    (pixels
                       [
                         j <-- j.value +:. 1; when_ (j.value ==:. 3) next_column;
                       ]);
                ]
                next_column;
            ] );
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
    let x = cell_x +: uresize px.value 9 in
    let y = cell_y +: uresize py.value 8 in
    let colour =
      mux2 (sm.is Row)
        (mux2 bit (of_int ~width:4 2) (of_int ~width:4 1))
        (mux2 (q.dy ==:. 0) (of_int ~width:4 3) (of_int ~width:4 4))
    in
    let drawing = sm.is Row |: (sm.is Hits &: bit) in
    {
      Quartzite_drivers.Vga_framebuffer.Write.address =
        reg spec (mux2 (sm.is Clear) n.value (Aof.Screen.address ~x ~y));
      data = reg spec (mux2 (sm.is Clear) (zero 4) colour);
      enable = reg spec (sm.is Clear |: drawing);
    }
  in
  let at row col ch =
    concat_msb [ of_int ~width:5 row; of_int ~width:7 col; ch ]
  in
  let label =
    mux n.value
      (List.concat_map labels ~f:(fun (row, col, s) ->
           String.to_list s
           |> List.mapi ~f:(fun i ch -> at row (col + i) (of_char ch))))
  in
  let answer =
    let second = n.value >=:. 10 in
    let i = uresize (mux2 second (n.value -:. 10) n.value) 4 in
    let chars p = Aof.Decimal.chars (concat_lsb p) in
    concat_msb
      [
        of_int ~width:5 1;
        mux2 second (of_int ~width:7 54) (of_int ~width:7 14) +: uresize i 7;
        mux i (List.map2_exn (chars p2) (chars p1) ~f:(mux2 second));
      ]
  in
  let text = mux2 (sm.is Labels) label answer in
  let state =
    Overlay.Of_signal.pack
      {
        Overlay.show = show.value;
        k = k.value;
        xs = Array.map xs ~f:(fun x -> x.value);
        ys = Array.map ys ~f:(fun y -> y.value);
        text_row = select text 19 15;
        text_column = select text 14 8;
        text_char = select text 7 0;
        text_enable = sm.is Labels |: sm.is Answers;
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
    let boxes =
      Quartzite_drivers.Vga.Layer.build timing ~latency:1 ~f:(fun ~x ~y ->
          let frame s = reg pspec ~enable:(x ==:. 0 &: (y ==:. 0)) s in
          let x = uresize x 11 in
          let y = uresize y 11 in
          let size = uresize (frame o.k) 11 in
          let inside lo v pad =
            v +:. pad >=: lo &: (v <: lo +: sll size 1 +:. pad)
          in
          let box =
            List.map2_exn (Array.to_list o.xs) (Array.to_list o.ys)
              ~f:(fun bx by ->
                let bx = sll (uresize (frame bx) 11) 1 in
                let by = sll (uresize (frame by) 11) 1 in
                inside bx x 4 &: inside by y 4
                &: ~:(inside bx x 2 &: inside by y 2))
            |> reduce ~f:( |: )
          in
          {
            Quartzite_drivers.Vga.Layer.colour =
              Vga.of_rgb24_signal (of_int ~width:24 0xffffff);
            opaque = reg pspec (box &: frame o.show);
          })
    in
    [ boxes; text ]
  in
  { Aof.Day_intf.event_ready = sm.is Idle; write; layers = { state; create } }

let reference input =
  let lines =
    String.split_lines input |> List.map ~f:String.strip
    |> List.filter ~f:(Fn.non String.is_empty)
    |> Array.of_list
  in
  let h = Array.length lines in
  let w = String.length lines.(0) in
  let tree r c =
    r >= 0 && r < h && c >= 0 && c < w && Char.equal lines.(r).[c] '#'
  in
  let p1 = ref 0 in
  let p2 = ref 0 in
  for r = 0 to h - 1 do
    for c = 0 to w - 1 do
      if tree r c then
        for dx = 1 to w do
          for dy = 0 to w do
            if
              tree (r + dy) (c + dx)
              && tree (r + dx + dy) (c + dx - dy)
              && tree (r + dx) (c - dy)
            then (
              Int.incr p2;
              if dy = 0 then Int.incr p1)
          done
        done
    done
  done;
  (Int64.of_int !p1, Int64.of_int !p2)
