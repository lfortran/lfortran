! ETIME function form with a strided struct component designator (`w%y`).
! GFortran omits copy-out for `w%y` in the function form, so this test runs on
! LLVM only; the subroutine form is verified against GFortran in etime_01.f90.
program etime_03
    implicit none
    type :: pair_t
        integer :: id
        real(4) :: y
    end type
    type(pair_t) :: w(2)
    real(4) :: res

    w(1) = pair_t(1, -1.0)
    w(2) = pair_t(2, -1.0)
    res = etime(w%y)
    if (res < 0.0) error stop 1
    if (w(1)%y < 0.0 .or. w(2)%y < 0.0) error stop 2
    if (abs(res - (w(1)%y + w(2)%y)) > 1.0e-5) error stop 3
    if (w(1)%id /= 1 .or. w(2)%id /= 2) error stop 4
    print *, "ok"
end program
