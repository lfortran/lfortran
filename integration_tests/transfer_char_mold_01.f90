module transfer_char_mold_01_m
implicit none
contains

    ! SIZE= is only known at run time
    subroutine with_size(n)
        integer, intent(in) :: n
        character(len=1), allocatable :: c(:)
        character(len=1) :: f(4)
        character(len=3) :: d(2)
        integer :: i(2), k
        i = [ichar("a") + 256*(ichar("b") + 256*(ichar("c") + 256*ichar("d"))), &
             ichar("e") + 256*(ichar("f") + 256*(ichar("g") + 256*ichar("h")))]
        allocate(c(n))
        c = transfer(i, c, n)
        if (size(c) /= n) error stop 1
        do k = 1, min(n, 8)
            if (c(k) /= achar(ichar("a") + k - 1)) error stop 2
        end do
        if (n == 8) then
            c(5:8) = transfer(i(1:1), c, n - 4)
            if (any(c /= ["a", "b", "c", "d", "a", "b", "c", "d"])) error stop 3
            ! in an expression
            if (any(transfer(i, c, n - 6) /= ["a", "b"])) error stop 4
        end if
        f = transfer(i, "x", min(n, 4) + max(4 - n, 0))
        if (any(f /= ["a", "b", "c", "d"])) error stop 5
        d = transfer(i, d, n/n + 1)
        if (any(d /= ["abc", "def"])) error stop 6
    end subroutine

    ! the size of the source is only known at run time (#17589)
    subroutine assumed_shape(s)
        integer(1), intent(in) :: s(:)
        character(len=2) :: c(4)
        character(len=3), allocatable :: d(:)
        c = transfer(s, c)
        if (any(c /= ["wx", "yz", "pq", "rs"])) error stop 7
        allocate(d(3))
        d = transfer(s, d)
        if (size(d) /= 3) error stop 8
        if (any(d(1:2) /= ["wxy", "zpq"])) error stop 9
        if (d(3)(1:2) /= "rs") error stop 10
    end subroutine

    subroutine real_source(x, n)
        integer, intent(in) :: n
        real(8), intent(in) :: x(n)
        character(len=8) :: c(n)
        real(8) :: y(n)
        integer :: k
        do k = 1, 3
            c = transfer(x, c, n)
            y = transfer(c, y)
            if (any(y /= x)) error stop 11
        end do
    end subroutine

end module

program transfer_char_mold_01
use transfer_char_mold_01_m
implicit none
character(len=1), allocatable :: c(:)
integer :: n
n = 32
allocate(c(n))
! the result is longer than the source: its remaining part is undefined
c = transfer([1], c, n)
if (size(c) /= 32) error stop 12
if (any(ichar(c(1:4)) /= [1, 0, 0, 0]) .and. any(ichar(c(1:4)) /= [0, 0, 0, 1])) error stop 13
call with_size(8)
call with_size(2)
call with_size(5)
call assumed_shape([integer(1) :: 119, 120, 121, 122, 112, 113, 114, 115])
call real_source([1.5d0, -2.25d0, 3.0d0], 3)
print *, "ok"
end program
