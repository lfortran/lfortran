module arrays_large_broadcast_init_01_mod
    implicit none
    integer, parameter :: mod_n = 10000000
    integer, parameter :: mod_m = 1000
    integer :: mod_x(mod_n) = 0
    integer :: mod_z(mod_m) = 11
    real :: mod_r(mod_m) = 2
end module arrays_large_broadcast_init_01_mod

program arrays_large_broadcast_init_01
    use arrays_large_broadcast_init_01_mod
    implicit none
    integer, parameter :: n = 10000000
    integer, parameter :: m = 1000
    integer(8), parameter :: n8 = 1000_8
    integer :: x(n) = 0
    real :: y(n) = 0
    integer :: z(m) = 7
    real :: r(m) = 1.5
    real :: r_cast(m) = 3
    logical :: lf(m) = .false.
    logical :: lt(m) = .true.
    complex :: c(m) = (1.5, -2.5)
    character(len=4) :: s(m) = 'ab'
    integer :: mat(20, 50) = -4
    integer :: lb(-5:m) = 9
    integer :: a8(n8) = 5
    integer :: iter

    if (x(1) /= 0 .or. x(n) /= 0) error stop 1
    if (y(1) /= 0.0 .or. y(n) /= 0.0) error stop 2
    if (z(1) /= 7 .or. z(m) /= 7) error stop 3
    if (r(1) /= 1.5 .or. r(m) /= 1.5) error stop 4
    if (r_cast(1) /= 3.0 .or. r_cast(m) /= 3.0) error stop 5
    if (lf(1) .or. lf(m)) error stop 6
    if (.not. lt(1) .or. .not. lt(m)) error stop 7
    if (c(1) /= (1.5, -2.5) .or. c(m) /= (1.5, -2.5)) error stop 8
    if (s(1) /= 'ab  ' .or. s(m) /= 'ab  ') error stop 9
    if (mat(1, 1) /= -4 .or. mat(20, 50) /= -4) error stop 10
    if (lb(-5) /= 9 .or. lb(0) /= 9 .or. lb(m) /= 9) error stop 11
    if (a8(1) /= 5 .or. a8(n8) /= 5) error stop 12

    if (mod_x(1) /= 0 .or. mod_x(mod_n) /= 0) error stop 13
    if (mod_z(1) /= 11 .or. mod_z(mod_m) /= 11) error stop 14
    if (mod_r(1) /= 2.0 .or. mod_r(mod_m) /= 2.0) error stop 15

    call check_save_sub(1)
    call check_save_sub(2)

    do iter = 1, 2
        block
            integer, save :: bx(m) = 17
            if (iter == 1) then
                if (bx(1) /= 17 .or. bx(m) /= 17) error stop 16
                bx(1) = 42
            else
                if (bx(1) /= 42 .or. bx(m) /= 17) error stop 17
            end if
        end block
    end do

contains

    subroutine check_save_sub(call_no)
        integer, intent(in) :: call_no
        integer, save :: sx(n) = 0
        integer, save :: sz(m) = 13
        if (call_no == 1) then
            if (sx(1) /= 0 .or. sx(n) /= 0) error stop 18
            if (sz(1) /= 13 .or. sz(m) /= 13) error stop 19
            sx(1) = 99
            sz(1) = 88
        else
            if (sx(1) /= 99 .or. sx(n) /= 0) error stop 20
            if (sz(1) /= 88 .or. sz(m) /= 13) error stop 21
        end if
    end subroutine check_save_sub

end program arrays_large_broadcast_init_01
