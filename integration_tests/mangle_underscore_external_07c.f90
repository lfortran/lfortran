integer(c_int) function mue07_wrapper(x) bind(c, name="mue07_add") result(r)
    use iso_c_binding, only: c_int
    use mangle_underscore_external_07_mod, only: mue07_add
    implicit none
    integer(c_int), value :: x
    integer :: y
    call mue07_add(x, y)
    r = 100 + y
end function
