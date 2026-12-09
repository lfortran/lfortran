! Named COMMON block declared in a separately compiled module and blank COMMON
! are shared with C under --mangle-underscore-external --separate-compilation (#18537).
program common_65
    use, intrinsic :: iso_c_binding, only: c_int
    use common_65_mod
    implicit none

    integer(c_int) :: z
    common // z

    interface
        integer(c_int) function c65_get_blk() bind(c)
            import :: c_int
        end function
        subroutine c65_set_blk(v) bind(c)
            import :: c_int
            integer(c_int), value :: v
        end subroutine
        integer(c_int) function c65_get_blnk() bind(c)
            import :: c_int
        end function
    end interface

    call set_x(42_c_int)
    if (c65_get_blk() /= 42_c_int) error stop 1
    call c65_set_blk(84_c_int)
    if (x /= 84_c_int) error stop 2

    z = 17_c_int
    if (c65_get_blnk() /= 17_c_int) error stop 3

    print *, x, z
end program common_65
