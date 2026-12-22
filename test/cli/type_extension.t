  $ echo profile=default > .ocamlformat
  $ echo 'type t += A | B' > extension.ml
  $ cp extension.ml extension.mli

Sparse mode breaks between constructors in both implementations and interfaces:

  $ ocamlformat --type-decl=sparse extension.ml
  type t +=
    | A
    | B
  $ ocamlformat --type-decl=sparse extension.mli
  type t +=
    | A
    | B

Compact mode keeps the constructors on one line when they fit:

  $ ocamlformat --type-decl=compact extension.ml
  type t += A | B
  $ ocamlformat --type-decl=compact extension.mli
  type t += A | B

A single short constructor stays on one line in both modes:

  $ echo 'type t += Only' > extension.ml
  $ cp extension.ml extension.mli
  $ ocamlformat --type-decl=sparse extension.ml
  type t += Only
  $ ocamlformat --type-decl=sparse extension.mli
  type t += Only
  $ ocamlformat --type-decl=compact extension.ml
  type t += Only
  $ ocamlformat --type-decl=compact extension.mli
  type t += Only
