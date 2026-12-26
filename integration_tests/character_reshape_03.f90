! reshape of character arrays whose size or length is only known at run time,
! used as an operand, an actual argument, or an output item
module character_reshape_03_m
    implicit none
contains
    elemental function twice(c) result(r)
        character(len=*), intent(in) :: c
        character(len=4) :: r
        r = c//c
    end function

    subroutine check(a, l, expected)
        character(len=*), intent(in) :: a(:, :)
        integer, intent(in) :: l
        character(len=*), intent(in) :: expected(:)
        integer :: i, j
        if (len(a) /= l) error stop
        if (size(a) /= size(expected)) error stop
        do j = 1, size(a, 2)
            do i = 1, size(a, 1)
                if (a(i, j) /= expected((j - 1)*size(a, 1) + i)) error stop
            end do
        end do
    end subroutine

    subroutine output(a)
        character(len=*), intent(in) :: a(:)
        character(len=20) :: line
        write (line, "(*(a, :, '|'))") reshape(a, [2, 2])
        if (line /= "bb|cc|aa|dd") error stop
        print *, reshape(a(4:1:-1), [size(a)])
    end subroutine

    subroutine assumed_rank(a, expected)
        character(len=*), intent(in) :: a(..)
        character(len=*), intent(in) :: expected(:)
        select rank (a)
        rank (1)
            call check(reshape(a, [2, size(a)/2]), 2, expected)
        rank (2)
            call check(reshape(a, [size(a), 1]), 2, expected)
        end select
    end subroutine
end module

program character_reshape_03
    use character_reshape_03_m
    implicit none
    character(len=:), allocatable :: s(:)
    character(len=2), allocatable :: f(:)
    character(len=2) :: r(4), m(2, 2), u(2, 4)
    character(len=4) :: d(2, 2)
    logical :: equal(2, 2)
    integer :: n, i
    n = 2
    allocate(character(len=2) :: s(4))
    allocate(f(4))
    do i = 1, 3 ! the temporaries are used more than once
        s = ["bb", "cc", "aa", "dd"]
        f = s
        call output(s)
        call output(f)
        print *, reshape(s, [4, 1])
        print *, reshape(f(1:n), [n])
        call check(reshape(s, [2, 2]), 2, ["bb", "cc", "aa", "dd"])
        call check(reshape(f, [n, n]), 2, ["bb", "cc", "aa", "dd"])
        call assumed_rank(f, ["bb", "cc", "aa", "dd"])
        call assumed_rank(reshape(f, [2, 2]), ["bb", "cc", "aa", "dd"])
        r = pack(reshape(s, [2, 2]), .true.)
        if (any(r /= ["bb", "cc", "aa", "dd"])) error stop
        m = transpose(reshape(s, [2, 2]))
        if (any([m] /= ["bb", "aa", "cc", "dd"])) error stop
        u = spread(reshape(s, [4]), 1, 2)
        if (any(u(1, :) /= s) .or. any(u(2, :) /= s)) error stop
        r = [reshape(s, [4])]
        if (any(r /= s)) error stop
        r = [reshape(f(3:4), [2]), reshape(f(1:n), [n])]
        if (any(r /= ["aa", "dd", "bb", "cc"])) error stop
        d = twice(reshape(s, [2, 2]))
        if (any([d] /= ["bbbb", "cccc", "aaaa", "dddd"])) error stop
        d = reshape(s, [2, 2])//reshape(f, [n, n])
        if (any([d] /= ["bbbb", "cccc", "aaaa", "dddd"])) error stop
        equal = reshape(s, [2, 2]) == reshape(f, [2, n], order=[2, 1])
        if (any([equal] .neqv. [.true., .false., .false., .true.])) error stop
        if (maxval(reshape(s, [2, 2])) /= "dd") error stop
        m = reshape(reshape(s, [1, 4]), [2, 2])
        if (any([m] /= s)) error stop
        associate (a => reshape(s, [n, 2]))
            call check(a, 2, ["bb", "cc", "aa", "dd"])
            if (a(1, 2) /= "aa") error stop
        end associate
        associate (a => reshape(f(1:n), [2]))
            if (any(a /= ["bb", "cc"])) error stop
        end associate
        s = reshape(s, [4])
        if (any(s /= f)) error stop
        f = "xx"
        where (reshape(s, [4]) == "aa") f = "yy"
        if (any(f /= ["xx", "xx", "yy", "xx"])) error stop
    end do
end program
