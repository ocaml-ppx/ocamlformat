(**************************************************************************)
(*                                                                        *)
(*                              OCamlFormat                               *)
(*                                                                        *)
(*            Copyright (c) Facebook, Inc. and its affiliates.            *)
(*                                                                        *)
(*      This source code is licensed under the MIT license found in       *)
(*      the LICENSE file in the root directory of this source tree.       *)
(*                                                                        *)
(**************************************************************************)

let project_root_witness = [".git"; ".hg"; "dune-project"]

let file_exists p = Stdlib.Sys.file_exists (Fpath.to_string p)

let is_project_root ~root dir =
  match root with
  | Some root -> Fpath.equal dir root
  | None ->
      List.exists project_root_witness ~f:(fun name ->
          file_exists Fpath.(dir / name) )

let dot_ocp_indent = ".ocp-indent"

let dot_ocamlformat = ".ocamlformat"

let dot_ocamlformat_ignore = ".ocamlformat-ignore"

let dot_ocamlformat_enable = ".ocamlformat-enable"

type configuration_file = Ocamlformat of Fpath.t | Ocp_indent of Fpath.t

let root_ocamlformat_file ~root =
  let root =
    match root with Some p -> p | None -> Fpath.v (Stdlib.Sys.getcwd ())
  in
  Fpath.(root / dot_ocamlformat)

(* Global config file lookup, following the XDG Base Directory
   Specification: the user config file
   ([$XDG_CONFIG_HOME]/[ocamlformat], or [$HOME/.config]/[ocamlformat] by
   default) is searched first, then the system config file in each of the
   directories of [$XDG_CONFIG_DIRS] ([/etc/xdg] by default). The first
   existing file wins. *)

let user_config () =
  let xdg_config_home =
    match Stdlib.Sys.getenv_opt "XDG_CONFIG_HOME" with
    | None | Some "" -> (
      match Stdlib.Sys.getenv_opt "HOME" with
      | None | Some "" -> None
      | Some home -> Some Fpath.(v home / ".config") )
    | Some xdg_config_home -> Some (Fpath.v xdg_config_home)
  in
  match xdg_config_home with
  | Some xdg_config_home ->
      let filename = Fpath.(xdg_config_home / "ocamlformat") in
      if file_exists filename then Some filename else None
  | None -> None

let system_config_dirs () =
  match Stdlib.Sys.getenv_opt "XDG_CONFIG_DIRS" with
  | None | Some "" -> [Fpath.v "/etc/xdg"]
  | Some dirs ->
      String.split_on_chars dirs ~on:[':']
      |> List.filter_map ~f:(fun dir ->
             if String.is_empty dir then Some (Fpath.v "/etc/xdg")
             else Some (Fpath.v dir) )

let system_config () =
  List.find_map (system_config_dirs ()) ~f:(fun dir ->
      let filename = Fpath.(dir / "ocamlformat") in
      if file_exists filename then Some filename else None )

let global_config () =
  match user_config () with
  | Some config -> Some config
  | None -> system_config ()

type t =
  { ignore_files: Fpath.t list
  ; enable_files: Fpath.t list
  ; configuration_files: configuration_file list
  ; project_root: Fpath.t option }

let make ~disable_conf_files ~ocp_indent_config ~root ~file =
  let dir = Fpath.(file |> split_base |> fst) in
  let volume, dir = Fpath.split_volume dir in
  let segs = Fpath.segs dir |> List.rev in
  let rec aux fs ~segs =
    match segs with
    | [] | [""] -> fs
    | "" :: upper_segs -> aux fs ~segs:upper_segs
    | _ :: upper_segs ->
        let sep = Fpath.dir_sep in
        let dir = Fpath.v (volume ^ String.concat ~sep (List.rev segs)) in
        let fs =
          { fs with
            ignore_files=
              (let filename = Fpath.(dir / dot_ocamlformat_ignore) in
               if file_exists filename then filename :: fs.ignore_files
               else fs.ignore_files )
          ; enable_files=
              (let filename = Fpath.(dir / dot_ocamlformat_enable) in
               if file_exists filename then filename :: fs.enable_files
               else fs.enable_files )
          ; configuration_files=
              ( if disable_conf_files then []
                else
                  let f_1 = Fpath.(dir / dot_ocamlformat) in
                  let files =
                    if file_exists f_1 then
                      Ocamlformat f_1 :: fs.configuration_files
                    else fs.configuration_files
                  in
                  if ocp_indent_config then
                    let f_2 = Fpath.(dir / dot_ocp_indent) in
                    if file_exists f_2 then Ocp_indent f_2 :: files
                    else files
                  else files ) }
        in
        (* Inside a detected project, configs are applied in top-down
           starting from the project root (i.e. excluding the global config
           file). *)
        if is_project_root ~root dir then {fs with project_root= Some dir}
        else aux fs ~segs:upper_segs
  in
  let fs =
    aux ~segs
      { ignore_files= []
      ; enable_files= []
      ; configuration_files= []
      ; project_root= None }
  in
  (* When no [.ocamlformat] config file has been found anywhere (in the
     project or in an ancestor directory), fall back to the global config
     file, searched in the user configuration directory and then in the
     system configuration directories. The global config is applied even
     without [--enable-outside-detected-project]: by installing a global
     config file, a user or an administrator explicitly chooses it to be
     the default style, so there is no reason to refuse to apply it. *)
  if List.is_empty fs.configuration_files then
    match global_config () with
    | Some config -> {fs with configuration_files= [Ocamlformat config]}
    | None -> fs
  else fs

let has_ocamlformat_file fs =
  List.exists fs.configuration_files ~f:(function
    | Ocamlformat _ -> true
    | Ocp_indent _ -> false )
