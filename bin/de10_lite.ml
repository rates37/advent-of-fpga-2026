(* Usage: dune exec de10_lite.exe -day N -input <file>  , followed by any of quartzite regular flags (-emit-project <DIR>, -compile, -program, ...)*)
open Board_top.Board

let day = ref (-1)
let input = ref ""

let () =
  main ~message_policy:Board_top.message_policy
    ~extra_args:
      [
        ("-day", Stdlib.Arg.Set_int day, "N  day to build");
        ("-input", Stdlib.Arg.Set_string input, "FILE  puzzle input");
      ]
    ~project:(lazy (Printf.sprintf "day%02d" !day))
    (fun scope i ->
      if String.equal !input "" then failwith "Need to provide an input file";
      let input = In_channel.with_open_bin !input In_channel.input_all in
      match Days.find !day with
      | None -> failwith (Printf.sprintf "Day %d not found" !day)
      | Some (Plain d) -> Board_top.create d ~input scope i
      | Some (With_sdram d) -> Board_top.create_sdram d ~input scope i)
