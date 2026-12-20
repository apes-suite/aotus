title: Compiler Support

Aotus is written in Fortran 2008 and relies on C interoperability through
`iso_c_binding`, deferred-length allocatable character strings, and Fortran
2008 intrinsics such as `new_line` and `storage_size`. The bundled Lua 5.5.1
library and the Lua dump wrapper also require a compatible C compiler.

The waf configuration checks for `iso_c_binding` support and uses Fortran 2008
standard-checking flags in its standard and debug configurations. Quadruple
and extended-double precision interfaces are optional under waf: if the
compiler provides `selected_real_kind(33)` or `selected_real_kind(18)`, the
corresponding modules are built; otherwise dummy modules omit those interfaces.
The FPM build compiles the precision modules directly and therefore requires
compiler support for both kinds.

Tested compilers
----------------

* **GNU gfortran 14.2** (with GCC 14.2) on Linux x86_64: all unit tests pass
  with quadruple precision (kind 16) and extended double precision (kind 10)
  available.

Other compilers
---------------

Waf includes compiler flag configurations for additional Fortran compilers (see
`fortran_compiler.py`). These configurations are not currently tested, but
Aotus is expected to compile with any Fortran 2008 conforming compiler that
provides the required C interoperability and intrinsics.
