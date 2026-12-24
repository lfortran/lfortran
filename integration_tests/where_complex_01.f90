program where_complex_01
    ! Masked assignments to complex elements around the block size of 32
    implicit none
    type :: t
        integer, allocatable :: k(:)
        complex(8), allocatable :: v(:)
    end type
    type(t) :: a
    complex(8), allocatable :: e(:), w(:, :)
    integer :: n, i, j, s, pos(3)

    do n = 0, 100
        allocate(a%k(0:n-1), a%v(-1:n-2), e(n))
        do s = 1, 3
            pos = [1, max(1, n/2), n]
            a%k = 0
            if (n > 0) a%k(pos(s)-1) = 7
            a%v = [(cmplx(i, -i, 8), i = 1, n)]
            e = a%v
            do i = 1, n
                if (a%k(i-1) == 7) e(i) = (0d0, 0d0)
            end do
            where (7 == a%k) a%v = 0
            if (any(a%v /= e)) error stop 1
        end do

        ! All, none and some elements; the value reads another array
        a%k = [(mod(i, 5), i = 1, n)]
        a%v = [(cmplx(i, 2, 8), i = 1, n)]
        where (a%k < 5) a%v = a%v*2
        where (a%k > 5) a%v = 1
        if (any(a%v /= [(cmplx(2*i, 4, 8), i = 1, n)])) error stop 2
        where (a%k == 3 .and. .not. a%k == 4) a%v = a%v + e
        do i = 1, n
            if (mod(i, 5) == 3) then
                if (a%v(i-2) /= cmplx(2*i, 4, 8) + e(i)) error stop 3
            else
                if (a%v(i-2) /= cmplx(2*i, 4, 8)) error stop 4
            end if
        end do

        ! Sections with a stride, and an array of rank two
        allocate(w(3, 2*n))
        w = 5
        where (a%k(n-1:0:-1) == 1) w(2, 2*n:1:-2) = a%v(n-2:-1:-1)
        do i = 1, n
            if (mod(i, 5) == 1) then
                if (w(2, 2*i) /= a%v(i-2)) error stop 5
                w(2, 2*i) = 5
            end if
        end do
        if (any(w /= 5)) error stop 6
        w(1, :) = 6
        where (real(w) > 5.5d0) w = 5
        where (w == 5) w = 1
        if (any(w /= 1)) error stop 7
        do j = 1, 2*n
            if (sum(w(:, j)) /= 3) error stop 8
        end do
        deallocate(a%k, a%v, e, w)
    end do
    do n = 1, 100
        call limits(n)
    end do
    print *, "ok"

contains

    ! Bounds at the limits of the default integers
    subroutine limits(n)
        integer, intent(in) :: n
        integer, parameter :: h = huge(1)
        integer, allocatable :: low(:), high(:)
        complex, allocatable :: x(:), y(:)
        allocate(low(-h:-h+n-1), high(h-n:h-1), x(-h:-h+n-1), y(h-n:h-1))
        low = 0
        low(-h+n-1) = 1
        high = low
        x = 1
        y = 1
        where (low == 1) x = 3
        where (high == 1) y = 3
        if (sum(real(x)) /= n + 2 .or. real(x(-h+n-1)) /= 3) error stop 9
        if (sum(real(y)) /= n + 2 .or. real(y(h-1)) /= 3) error stop 10
    end subroutine

end program
