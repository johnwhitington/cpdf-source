Prerequisites to build
----------------------

The OCaml compiler, version 5.1 or later

[https://ocaml.org](https://ocaml.org)

The camlpdf library

[https://github.com/johnwhitington/camlpdf](https://www.github.com/johnwhitington/camlpdf)

The dune build system, version 3.0 or later

[https://dune.build](https://dune.build)

If you are using the OPAM package manager:

[https://opam.ocaml.org](http://opam.ocaml.org)

these can be installed by:

```
opam install dune camlpdf
```

To build
--------

If downloading from Github, obtain the correct source. This means choosing the
tag for a particular version, such as "v2.9.3". The head of the master branch
is unstable.

1. Type `dune build` to build the cpdf executable and the library. The
   executable is copied to `cpdf` in this folder.

2. Type `dune install` to install the cpdf executable and the OCaml cpdf
   library.

Alternatively, the library and command-line binary can be installed by

```
opam install cpdf
```

To build the library documentation
----------------------------------

Type `dune build @doc` to build the documentation for the cpdf OCaml library in
`_build/default/_doc/_html/`. This requires odoc, which can be installed by

```
opam install odoc
```

The documentation is also online at
[https://coherentpdf.com/cpdf/](https://coherentpdf.com/cpdf/).
