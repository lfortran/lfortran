! Real and complex arrays with many static values keep the bits of every
! value: negative zero, NaN with a payload, infinity, subnormal numbers.
! Keep each array >= 1024 elements and <= 1 MB so it stays static rather than
! being moved to .bss by startup constant initialization.
module data_large_saved_08_mod
implicit none
integer, parameter :: n = 2000
integer(8), parameter :: b8(5) = [-9223372036854775807_8 - 1_8, &
    9221120237041090851_8, 9218868437227405312_8, 1_8, 4613937818241073152_8]
integer(4), parameter :: b4(5) = [-2147483647 - 1, 2143289393, 2139095040, &
    1, 1077936128]
real(8), parameter :: zero8 = transfer(b8(1), 0d0), nan8 = transfer(b8(2), 0d0)
real(8), parameter :: inf8 = transfer(b8(3), 0d0), tiny8 = transfer(b8(4), 0d0)
real(4), parameter :: zero4 = transfer(b4(1), 0e0), nan4 = transfer(b4(2), 0e0)
real(4), parameter :: inf4 = transfer(b4(3), 0e0), tiny4 = transfer(b4(4), 0e0)
real(8), target :: m(2000)
data m /400*zero8, 400*nan8, 400*inf8, 400*tiny8, 400*3d0/
contains

    subroutine check(call_no, i)
        integer, intent(in) :: call_no
        integer, intent(in) :: i(5)
        integer :: k
        real(8) :: a(n)
        real(4) :: s(2*n)
        complex(8) :: z(n)
        complex(4) :: c(n)
        real(8), pointer :: p(:)
        data a(11) /zero8/, a(12) /nan8/, a(13) /inf8/, a(14) /tiny8/, a(15) /3d0/
        data s(11) /zero4/, s(12) /nan4/, s(13) /inf4/, s(14) /tiny4/, s(15) /3e0/
        data z(7) /(3d0, -2d0)/, z(n) /(0d0, 5d0)/
        data c(7) /(3e0, -2e0)/, c(n) /(0e0, 5e0)/
        p => m(400:)
        do k = 1, 5
            if (transfer(a(10 + i(k)), 0_8) /= b8(k)) error stop 1
            if (transfer(s(10 + i(k)), 0_4) /= b4(k)) error stop 2
            if (transfer(m(400*i(k)), 0_8) /= b8(k)) error stop 3
            if (transfer(p(400*i(k) - 399), 0_8) /= b8(k)) error stop 4
        end do
        if (transfer(a(i(5)), 0_8) /= 0 .or. transfer(a(n), 0_8) /= 0) error stop 5
        if (transfer(s(i(5)), 0_4) /= 0 .or. transfer(s(2*n), 0_4) /= 0) error stop 6
        if (z(7) /= (3d0, -2d0) .or. z(n) /= (0d0, 5d0)) error stop 7
        if (c(7) /= (3e0, -2e0) .or. c(n) /= (0e0, 5e0)) error stop 8
        if (z(8) /= cmplx(call_no - 1, 0, 8) .or. c(6) /= 0) error stop 9
        z(8) = z(8) + 1
    end subroutine

end module

program data_large_saved_08
use data_large_saved_08_mod
implicit none
call check(1, [1, 2, 3, 4, 5])
call check(2, [1, 2, 3, 4, 5])
end program
