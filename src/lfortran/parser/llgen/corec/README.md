# corec

A copy of [corec](https://github.com/certik/corec) (MIT license, see
`LICENSE`) at commit `d6fa1bb` (certik/corec#49): `base/` without the math
functions, and the Linux, macOS and Windows platforms. The parser generator
links it with the C runtime: its `main` calls `platform_init`, and it is
built with `PLATFORM_SKIP_ENTRY` and `COREC_STDLIB_PROVIDES_MEM` (see
`../CMakeLists.txt`).

To update it, copy the same files from a newer corec.
