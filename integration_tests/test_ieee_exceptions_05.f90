program test_ieee_exceptions_05
    use, intrinsic :: ieee_exceptions
    implicit none

    type :: holder_t
        type(ieee_modes_type) :: saved_modes
    end type

    type(ieee_modes_type) :: m
    type(ieee_status_type) :: s
    type(holder_t) :: h

    call ieee_get_modes(m)
    call ieee_set_modes(m)

    call ieee_get_modes(modes=h%saved_modes)
    call ieee_set_modes(modes=h%saved_modes)

    call ieee_get_status(s)
    call ieee_set_modes(h%saved_modes)
    call ieee_set_status(s)

    call test_only_import()
    call test_via_ieee_arithmetic()
    print *, "ok"

contains

    subroutine test_only_import()
        use, intrinsic :: ieee_exceptions, only: ieee_modes_type, &
            ieee_get_modes, ieee_set_modes
        type(ieee_modes_type) :: local_modes
        call ieee_get_modes(local_modes)
        call ieee_set_modes(local_modes)
    end subroutine

    subroutine test_via_ieee_arithmetic()
        use, intrinsic :: ieee_arithmetic, only: ieee_modes_type, &
            ieee_get_modes, ieee_set_modes
        type(ieee_modes_type) :: arith_modes
        call ieee_get_modes(arith_modes)
        call ieee_set_modes(arith_modes)
    end subroutine

end program
