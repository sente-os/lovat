(* Where SDL2 is, as pkg-config has it. *)
module C = Configurator.V1

let () =
  C.main ~name:"sdl2" (fun c ->
      let found =
        Option.bind (C.Pkg_config.get c) (fun pkg_config ->
            C.Pkg_config.query pkg_config ~package:"sdl2")
      in
      match found with
      | Some { cflags; libs } ->
          C.Flags.write_sexp "c_flags.sexp" cflags;
          C.Flags.write_sexp "c_library_flags.sexp" libs
      | None -> C.die "pkg-config finds no SDL2: install it")
