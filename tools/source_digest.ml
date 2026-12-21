(* Prints an OCaml module binding [digest] to the hex digest of the named
   source files, in argument order. Used to bind projector versions to code. *)
let () =
  let files = List.tl (Array.to_list Sys.argv) in
  let read f = In_channel.with_open_bin f In_channel.input_all in
  let material = String.concat "\000" (List.map (fun f -> f ^ "\000" ^ read f) files) in
  Printf.printf "let digest = %S\n" (Digest.BLAKE256.to_hex (Digest.BLAKE256.string material))
