open! Base
open Hardcaml
open Signal

let width = 320
let height = 240
let bpp = 4
let address_bits = address_bits_for (width * height)

let address ~x ~y =
  let a = uresize y address_bits *: of_int ~width:address_bits width in
  uresize a address_bits +: uresize x address_bits

let no_write =
  {
    Quartzite_drivers.Vga_framebuffer.Write.address = zero address_bits;
    data = zero bpp;
    enable = gnd;
  }
