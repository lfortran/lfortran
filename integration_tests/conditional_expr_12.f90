! Fortran 2023 scalar conditional expressions whose arms reference functions
! returning a finalizable derived type: only the selected arm may be evaluated
! and finalized (F2023 10.1.4 NOTE 3; F2018 7.5.6.3 p5).
!
! This test is not labelled `gfortran`, for the same reason as
! conditional_expr_01 to 11 (see integration_tests/CMakeLists.txt).
module conditional_expr_12_mod
    implicit none
    integer :: nmk = 0
    integer :: nfin = 0

    type :: box_t
        integer :: v = 0
    contains
        final :: finalize_box
    end type
contains
    subroutine finalize_box(self)
        type(box_t), intent(inout) :: self
        nfin = nfin + 1
        self%v = -1
    end subroutine

    function mk(k) result(r)
        integer, intent(in) :: k
        type(box_t) :: r
        nmk = nmk + 1
        r%v = k
    end function

    integer function pv(s)
        type(box_t), intent(in) :: s
        pv = s%v
    end function

    function label(s) result(res)
        type(box_t), intent(in) :: s
        character(:), allocatable :: res
        if (s%v < 10) then
            res = "small"
        else
            res = "big"
        end if
    end function
end module

program conditional_expr_12
    use conditional_expr_12_mod
    implicit none
    integer :: i, n
    real :: x
    logical :: ok
    character(:), allocatable :: s

    ! Plain intrinsic scalar (integer) in a loop
    n = 0
    do i = 1, 3
        n = n + (i > 1 ? pv(mk(i)) : pv(mk(10 * i)))
    end do
    if (n /= 15) error stop 1
    if (nmk /= 3) error stop 2
    if (nfin /= 3) error stop 3

    ! Nested scalar conditional expression
    n = (nmk == 3 ? (nfin == 3 ? pv(mk(7)) : pv(mk(8))) : pv(mk(9)))
    if (n /= 7) error stop 4
    if (nmk /= 4) error stop 5
    if (nfin /= 4) error stop 6

    ! Real and logical scalar results
    x = (n == 7 ? real(pv(mk(4))) : real(pv(mk(5))))
    if (abs(x - 4.0) > 1.0e-6) error stop 7
    if (nmk /= 5) error stop 8
    if (nfin /= 5) error stop 9

    ok = (n /= 7 ? pv(mk(1)) > 0 : pv(mk(2)) == 2)
    if (.not. ok) error stop 10
    if (nmk /= 6) error stop 11
    if (nfin /= 6) error stop 12

    ! Deferred-length character scalar result (requires allocatable temporary)
    s = (n == 7 ? label(mk(20)) : label(mk(2)))
    if (s /= "big") error stop 13
    if (nmk /= 7) error stop 14
    if (nfin /= 7) error stop 15

    s = (n /= 7 ? label(mk(20)) : label(mk(2)))
    if (s /= "small") error stop 16
    if (nmk /= 8) error stop 17
    if (nfin /= 8) error stop 18
end program
