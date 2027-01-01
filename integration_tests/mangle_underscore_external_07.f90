! With --mangle-underscore-external an external procedure `f` is named `f_`, so
! it can be linked with a C wrapper that has the binding label `f`.
program mangle_underscore_external_07
    use iso_c_binding, only: c_int
    use mangle_underscore_external_07_mod, only: mue07_add
    implicit none
    interface
        integer(c_int) function mue07_c_add(x) bind(c, name="mue07_add")
            import :: c_int
            integer(c_int), value :: x
        end function
    end interface
    integer :: y
    call mue07_add(1, y)
    if (y /= 11) error stop 1
    if (mue07_c_add(2_c_int) /= 112) error stop 2
end program mangle_underscore_external_07
