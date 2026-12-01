(* valid/data in a single direction, and ready in the other direction.
   A transfer occurs on a cycle with both valid and ready high.
   Once valid is high, it stays high until the transfer occurs.
*)
open! Base
open Hardcaml

type 'a t = { valid : Signal.t; data : 'a }

let fire t ~ready = Signal.(t.valid &: ready)
