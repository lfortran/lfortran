program iso_c_binding_11
    use, intrinsic :: iso_c_binding, only: c_int, c_long, c_long_long, &
        c_size_t, c_intptr_t, c_ptrdiff_t, c_sizeof
    implicit none

    interface
        integer(c_int) function c_sizeof_long() bind(c, name="c_sizeof_long")
            import :: c_int
        end function

        integer(c_int) function c_sizeof_size_t() bind(c, name="c_sizeof_size_t")
            import :: c_int
        end function

        integer(c_int) function c_sizeof_long_long() bind(c, name="c_sizeof_long_long")
            import :: c_int
        end function

        integer(c_long) function c_add_long(a, b) bind(c, name="c_add_long")
            import :: c_long
            integer(c_long), value :: a, b
        end function
    end interface

    integer(c_long) :: x, res

    if (c_long /= c_sizeof_long()) error stop 1
    if (c_size_t /= c_sizeof_size_t()) error stop 2
    if (c_intptr_t /= c_sizeof_size_t()) error stop 3
    if (c_ptrdiff_t /= c_sizeof_size_t()) error stop 4
    if (c_long_long /= c_sizeof_long_long()) error stop 5

    x = 42_c_long
    if (int(c_sizeof(x), c_int) /= c_sizeof_long()) error stop 6

    res = c_add_long(100000_c_long, 200000_c_long)
    if (res /= 300000_c_long) error stop 7
end program
