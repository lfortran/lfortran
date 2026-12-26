! As implicit_argument_casting_06, but the procedures are functions, some of
! them defined before the reference. The result has the type of the definition.
function pick(i, values, offsets)
    implicit real(8) (a-h, o-z)
    integer :: offsets(2, 1, *)
    real(8) :: values(*)
    if (i == 0) offsets(1:2, 1, 1) = [3, 4]
    pick = values(i + 1) + offsets(2, 1, 1)
end function

function kpart(w, i)
    integer :: w(*)
    kpart = w(i)
end function

complex(8) function total(z, n)
    integer :: n, i
    complex(8) :: z(n)
    if (n == 1) z(1) = (2.0d0, 3.0d0)
    total = 0
    do i = 1, n
        total = total + z(i)
    end do
end function

subroutine driver(work)
    implicit real(8) (a-h, o-z)
    real(8) :: work(*)
    complex(8), external :: total
    real(8), external :: third
    v = pick(0, work(1), work(3))
    if (abs(v - 6.0d0) > 1.0d-14) error stop 1
    v = 1 + 2 * pick(1, work(1), work(3))
    if (abs(v - 15.0d0) > 1.0d-14) error stop 2
    if (abs(total(work(5), 1) - (2.0d0, 3.0d0)) > 1.0d-14) error stop 3
    if (abs(total(work(5), 2) - (3.0d0, 5.0d0)) > 1.0d-14) error stop 4
    if (kpart(work(3), 1) /= 3 .or. kpart(work(3), 2) /= 4) error stop 5
    if (abs(third(work(7), 2) - 2.0d0 / 3) > 1.0d-14) error stop 6
end subroutine

program implicit_argument_casting_08
    implicit none
    real(8) :: work(8)
    work = [2, 3, 0, 0, 0, 0, 1, 2]
    call driver(work)
end program

real(8) function third(z, i)
    integer :: i
    complex(8) :: z(*)
    if (i /= 2) error stop 7
    third = aimag(z(1)) / 3
end function
