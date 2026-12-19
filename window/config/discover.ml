(* Where SDL2 is: as --cflags and --libs say, when it is another system's that
   the program is built for, or else as pkg-config has it. *)
module C = Configurator.V1

let () =
  let cflags = ref "" in
  let libs = ref "" in
  let args =
    [
      ("--cflags", Arg.Set_string cflags, " how to compile with SDL2");
      ("--libs", Arg.Set_string libs, " how to link with SDL2");
    ]
  in
  C.main ~args ~name:"sdl2" (fun c ->
      let words = C.Flags.extract_blank_separated_words in
      let found =
        match words !libs with
        | _ :: _ as libs -> Some { C.Pkg_config.cflags = words !cflags; libs }
        | [] ->
            Option.bind (C.Pkg_config.get c) (fun pkg_config ->
                C.Pkg_config.query pkg_config ~package:"sdl2")
      in
      match found with
      | Some { cflags; libs } ->
          C.Flags.write_sexp "c_flags.sexp" cflags;
          C.Flags.write_sexp "c_library_flags.sexp" libs
      | None -> C.die "pkg-config finds no SDL2: install it")
