! Large DATA arrays whose bounds do not fit in 4 bytes, of higher rank, of
! several types, of a large derived type, declaration array constants, and
! elements that only look like zero.
module data_large_saved_06_m
    implicit none
    integer(8), parameter :: lo = 3000000000_8
    integer, parameter :: n = 400000
    integer :: g(lo:lo+n-1), gs(lo:lo+n-1)
    data g /200000*3, 200000*4/
    data gs(lo+2:lo+4) /3*7/
    integer :: decl_const(n) = reshape([3, 7], [n], pad=[0])
    integer :: c(-1:98, 200, 0:29)
    data c(:, 5, 7) /100*3/, c(9, :, 29) /200*4/, c(98, 200, 28) /5/
    type :: big_t
        real(8) :: big(n)
        integer :: k
    end type
    type(big_t) :: y(2)
    data y(2)%big(5) /4.0d0/, y(1)%k /3/
end module

subroutine ext_bounds(r)
    implicit none
    integer(8), parameter :: lo = -3000000000_8
    integer, intent(out) :: r(3)
    integer :: a(lo:lo+399999)
    data a /400000*3/
    r = [a(lo), a(lo+5), a(lo+399999)]
end subroutine

subroutine ext_types(ok)
    implicit none
    logical, intent(out) :: ok
    integer, parameter :: n = 600000
    integer(1) :: i1(2*n)
    integer(8) :: i8(n)
    real(4) :: r4(n)
    real(8) :: r8(2, n)
    complex(8) :: z(n)
    logical :: l(n)
    data i1 /n*-1_1, n*2_1/
    data i8(3:4) /2*5000000000_8/
    data r4 /n*-0.0/
    data r8 /n*1.5d0, n*0.0d0/
    data z /n*(1.0d0, -2.0d0)/
    data l /n*.true./
    ok = all(i1(:n) == -1_1) .and. all(i1(n+1:) == 2_1)
    ok = ok .and. sum(i8) == 10000000000_8 .and. i8(4) == 5000000000_8
    ok = ok .and. all(sign(1.0, r4) == -1.0)
    ok = ok .and. all(r8(:, :n/2) == 1.5d0) .and. all(r8(:, n/2+1:) == 0.0d0)
    ok = ok .and. all(z == (1.0d0, -2.0d0)) .and. all(l)
end subroutine

program data_large_saved_06
    use data_large_saved_06_m
    implicit none
    interface
        subroutine ext_bounds(r)
            integer, intent(out) :: r(3)
        end subroutine
        subroutine ext_types(ok)
            logical, intent(out) :: ok
        end subroutine
    end interface
    integer :: r(3), i, j, k, expected
    logical :: ok

    if (g(lo) /= 3 .or. g(lo+199999) /= 3) error stop 1
    if (g(lo+200000) /= 4 .or. g(lo+n-1) /= 4) error stop 2
    if (gs(lo+1) /= 0 .or. gs(lo+2) /= 7) error stop 3
    if (gs(lo+4) /= 7 .or. gs(lo+5) /= 0) error stop 4
    if (decl_const(1) /= 3 .or. decl_const(2) /= 7) error stop 10
    if (any(decl_const(3:) /= 0)) error stop 11
    do k = 0, 29
        do j = 1, 200
            do i = -1, 98
                expected = 0
                if (j == 5 .and. k == 7) expected = 3
                if (i == 9 .and. k == 29) expected = 4
                if (i == 98 .and. j == 200 .and. k == 28) expected = 5
                if (c(i, j, k) /= expected) error stop 5
            end do
        end do
    end do
    if (y(2)%big(5) /= 4.0d0 .or. y(2)%big(4) /= 0.0d0) error stop 8
    if (y(1)%k /= 3 .or. y(2)%k /= 0) error stop 9
    call ext_bounds(r)
    if (any(r /= 3)) error stop 6
    call ext_types(ok)
    if (.not. ok) error stop 7
end program
