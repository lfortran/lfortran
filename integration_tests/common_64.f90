! Named and blank COMMON blocks without BIND(C) use conventional external
! symbol names (blk64_, __BLNK__) so C code and external libraries share them,
! while BIND(C) blocks keep their binding labels (#18537).
program common_64
    use, intrinsic :: iso_c_binding, only: c_int
    implicit none

    integer(c_int) :: x, z, bc1, bc2, bc3
    common /blk64/ x
    common // z
    common /bindc_blk64/ bc1
    common /named_bindc64/ bc2
    common /empty_bindc64/ bc3
    bind(c) :: /bindc_blk64/
    bind(c, name="MyBlk64") :: /named_bindc64/
    bind(c, name="") :: /empty_bindc64/

    interface
        integer(c_int) function c64_get_blk() bind(c)
            import :: c_int
        end function
        subroutine c64_set_blk(v) bind(c)
            import :: c_int
            integer(c_int), value :: v
        end subroutine
        integer(c_int) function c64_get_blnk() bind(c)
            import :: c_int
        end function
        subroutine c64_set_blnk(v) bind(c)
            import :: c_int
            integer(c_int), value :: v
        end subroutine
        integer(c_int) function c64_get_bindc() bind(c)
            import :: c_int
        end function
        integer(c_int) function c64_get_named_bindc() bind(c)
            import :: c_int
        end function
        integer(c_int) function c64_get_empty_bindc() bind(c)
            import :: c_int
        end function
    end interface

    x = 42_c_int
    if (c64_get_blk() /= 42_c_int) error stop 1
    call c64_set_blk(99_c_int)
    if (x /= 99_c_int) error stop 2

    z = 7_c_int
    if (c64_get_blnk() /= 7_c_int) error stop 3
    call c64_set_blnk(13_c_int)
    if (z /= 13_c_int) error stop 4

    bc1 = 11_c_int
    if (c64_get_bindc() /= 11_c_int) error stop 5

    bc2 = 22_c_int
    if (c64_get_named_bindc() /= 22_c_int) error stop 6

    bc3 = 33_c_int
    if (c64_get_empty_bindc() /= 33_c_int) error stop 7

    print *, x, z, bc1, bc2, bc3
end program common_64
