! A SAVE allocatable allocated once, with its extents taken from dummy
! arguments, keeps its value between calls with --fast (#20428).
module save_52_m
    implicit none
contains
    subroutine accumulate(n, val)
        integer, intent(in) :: n
        real, intent(out) :: val
        real, allocatable, save :: buf(:)
        logical, save :: is_first = .true.
        if (is_first) then
            is_first = .false.
            allocate(buf(n))
            buf = 0.
        end if
        buf(1) = buf(1) + 1.
        val = buf(1)
    end subroutine accumulate

    integer function counter(m, n) result(r)
        integer, intent(in) :: m, n
        integer, allocatable, save :: work(:, :)
        logical, save :: is_first = .true.
        if (is_first) then
            is_first = .false.
            allocate(work(m, n))
            work = 0
        end if
        work(m, n) = work(m, n) + 2
        r = work(m, n)
    end function counter

    subroutine accumulate_literal(val)
        real, intent(out) :: val
        real, allocatable, save :: buf(:)
        logical, save :: is_first = .true.
        if (is_first) then
            is_first = .false.
            allocate(buf(4))
            buf = 0.
        end if
        buf(1) = buf(1) + 1.
        val = buf(1)
    end subroutine accumulate_literal
end module save_52_m

program save_52
    use save_52_m, only: accumulate, counter, accumulate_literal
    implicit none
    real :: v1, v2
    integer :: icall, k
    do icall = 1, 3
        call accumulate(4, v1)
        call accumulate_literal(v2)
        k = counter(3, 5)
        print *, icall, v1, v2, k
        if (abs(v1 - real(icall)) > 0) error stop 1
        if (abs(v2 - real(icall)) > 0) error stop 2
        if (k /= 2*icall) error stop 3
    end do
end program save_52
