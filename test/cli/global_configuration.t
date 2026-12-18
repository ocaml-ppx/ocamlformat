The global configuration should be used as a fallback when no
[.ocamlformat] file is found, without needing
[--enable-outside-detected-project].

  $ mkdir -p root xdg
  $ export XDG_CONFIG_HOME=../xdg
  $ echo 'break-cases = vertical' > xdg/ocamlformat

  $ cd root
  $ touch dune-project
  $ echo 'let _=match x with A->()|B->()' > test.ml

No [--enable-outside-detected-project], in a project without
[.ocamlformat]: the global configuration is applied as a fallback:

  $ HOME=../deephome ocamlformat test.ml
  let _ =
    match x with
    | A ->
        ()
    | B ->
        ()

The behavior with [--enable-outside-detected-project] is unchanged:

  $ HOME=../deephome ocamlformat --enable-outside-detected-project test.ml
  let _ =
    match x with
    | A ->
        ()
    | B ->
        ()

No global configuration:

  $ HOME=../deephome XDG_CONFIG_HOME= ocamlformat --enable-outside-detected-project test.ml
  let _ = match x with A -> () | B -> ()

No global configuration and no [--enable-outside-detected-project] disable
the formatting:

  $ HOME=../deephome XDG_CONFIG_HOME= ocamlformat test.ml
  File "test.ml", line 1:
  Warning: Ocamlformat disabled because [--enable-outside-detected-project] is not set and no [.ocamlformat] was found within the project (root: ../root)
  let _=match x with A->()|B->()

The system configuration directory ([$XDG_CONFIG_DIRS]) is used when no
user configuration exists:

  $ mkdir -p ../sysxdg
  $ echo 'margin = 30' > ../sysxdg/ocamlformat
  $ HOME=../deephome XDG_CONFIG_HOME= XDG_CONFIG_DIRS=../sysxdg ocamlformat test.ml
  let _ =
    match x with
    | A -> ()
    | B -> ()
