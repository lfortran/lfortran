module parameter_39_m
    implicit none
    type :: pair_t
        integer :: a
        real :: b
    end type
    integer, parameter :: p_int = 100
    integer, parameter :: p_int2 = 250
    integer(8), parameter :: p_int8 = 200_8
    real, parameter :: p_real = 3.5
    real(8), parameter :: p_real8 = 4.5d0
    logical, parameter :: p_log = .true.
    complex, parameter :: p_cmplx = (1.0, 2.0)
    type(pair_t), parameter :: p_struct = pair_t(42, 1.5)
end module

module parameter_39_ops
    use parameter_39_m
    implicit none
    integer, pointer :: held_int => null()
    integer, pointer :: held_int2 => null()
    integer, pointer :: held_loc => null()
    integer, pointer :: held_comp => null()
    integer(8), pointer :: held_int8 => null()
    real, pointer :: held_real => null()
    real(8), pointer :: held_real8 => null()
    logical, pointer :: held_log => null()
    complex, pointer :: held_cmplx => null()
contains
    subroutine save_int(x)
        integer, target :: x
        held_int => x
    end subroutine

    subroutine save_int2(x)
        integer, target :: x
        held_int2 => x
    end subroutine

    subroutine save_loc(x)
        integer, target :: x
        held_loc => x
    end subroutine

    subroutine save_comp(x)
        integer, target :: x
        held_comp => x
    end subroutine

    subroutine save_int8(x)
        integer(8), target :: x
        held_int8 => x
    end subroutine

    subroutine save_real(x)
        real, target :: x
        held_real => x
    end subroutine

    subroutine save_real8(x)
        real(8), target :: x
        held_real8 => x
    end subroutine

    subroutine save_log(x)
        logical, target :: x
        held_log => x
    end subroutine

    subroutine save_cmplx(x)
        complex, target :: x
        held_cmplx => x
    end subroutine

    subroutine init()
        integer, parameter :: loc_int = 55
        call save_int(p_int)
        call save_int2(p_int2)
        call save_loc(loc_int)
        call save_comp(p_struct%a)
        call save_int8(p_int8)
        call save_real(p_real)
        call save_real8(p_real8)
        call save_log(p_log)
        call save_cmplx(p_cmplx)
    end subroutine

    subroutine touch()
        integer :: a(2000)
        a = 7
        if (a(1) == 0) print *, a(1)
    end subroutine
end module

program parameter_39
    use parameter_39_ops
    implicit none
    call init()
    call touch()
    if (held_int /= 100) error stop 1
    if (held_int2 /= 250) error stop 2
    if (held_loc /= 55) error stop 3
    if (held_comp /= 42) error stop 4
    if (held_int8 /= 200_8) error stop 5
    if (abs(held_real - 3.5) > 1.0e-6) error stop 6
    if (abs(held_real8 - 4.5d0) > 1.0d-12) error stop 7
    if (.not. held_log) error stop 8
    if (abs(real(held_cmplx) - 1.0) > 1.0e-6 .or. &
        abs(aimag(held_cmplx) - 2.0) > 1.0e-6) error stop 9
    print *, "ok"
end program
