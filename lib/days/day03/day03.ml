open! Base
open Hardcaml
open Signal
module Vga = Quartzite_de10_lite.De10_lite.Peripherals.Vga

let number = 3
let max_size = 160
let bits = 8
let palette = Array.init 16 ~f:(fun _ -> 0)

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

let visualiser _ (_domain : Quartzite.Domain.t) ~event:_ ~frame_tick:_ =
  Aof.Day_intf.null_visualiser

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
