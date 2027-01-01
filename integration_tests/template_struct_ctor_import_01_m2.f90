! Instantiates `tmpl` in a separate module that does not USE `d1` or `d0`
! (and declares its own unrelated `d1`), so structure constructors and
! constants inside the template must import `d1` and `d0` into the
! instantiated scopes for module serialization and deserialization.
module template_struct_ctor_import_01_m2
    use template_struct_ctor_import_01_m1, only: tmpl
    implicit none

    type :: d1
        real :: y
    end type

    instantiate tmpl {integer}, only: holder, make_d1_runtime, &
        make_d0_runtime, direct_ctor, use_params
end module
