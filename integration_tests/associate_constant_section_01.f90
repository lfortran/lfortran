! ASSOCIATE with a section of a named constant or of a component of one: the
! associate name has the shape of the section and lower bounds of 1
module associate_constant_section_01_mod
    implicit none
    type :: track_t
        integer :: stops(5) = [3, 6, 9, 12, 15]
        character(len=4) :: names(3) = ["mill", "lake", "dock"]
    end type
    type(track_t), parameter :: track = track_t()
    integer, parameter :: primes(0:4) = [2, 3, 5, 7, 11]
end module

program associate_constant_section_01
    use associate_constant_section_01_mod
    implicit none
    real, parameter :: grid(2, 3) = reshape([1., 2., 3., 4., 5., 6.], [2, 3])
    character(len=3), parameter :: tags(4) = ["one", "two", "six", "ten"]
    integer, parameter :: none(0) = [integer ::]
    character(len=2), parameter :: blank(0) = [character(len=2) ::]
    integer :: i, n

    associate (p => primes(1:3))
        if (size(p) /= 3 .or. lbound(p, 1) /= 1 .or. ubound(p, 1) /= 3) error stop 1
        if (any(p /= [3, 5, 7])) error stop 2
    end associate
    associate (p => primes(4:0:-2), t => tags(2:3))
        if (size(p) /= 3 .or. any(p /= [11, 5, 2])) error stop 3
        if (size(t) /= 2 .or. any(t /= ["two", "six"])) error stop 4
    end associate
    associate (row => grid(2, :), block => grid(:, 2:3))
        if (size(row) /= 3 .or. any(abs(row - [2., 4., 6.]) > 1e-6)) error stop 5
        if (any(shape(block) /= [2, 2])) error stop 6
        if (abs(block(1, 2) - 5.) > 1e-6) error stop 7
    end associate
    n = 2
    do i = 1, 3
        associate (p => primes(i:i+n-1), e => primes(n:n-1))
            if (size(p) /= 2 .or. size(e) /= 0) error stop 8
            if (p(1) /= primes(i) .or. p(2) /= primes(i+1)) error stop 9
        end associate
    end do

    associate (s => track%stops(2:4), names => track%names(3:1:-2))
        if (size(s) /= 3 .or. sum(s) /= 27) error stop 10
        if (size(names) /= 2) error stop 11
        if (names(1) /= "dock" .or. names(2) /= "mill") error stop 12
    end associate
    associate (s => track%stops(:))
        if (size(s) /= 5 .or. s(5) /= 15) error stop 13
    end associate
    ! a section of an associate name that is not a variable
    associate (all => primes(:), twice => 2 * primes)
        associate (p => all(4:5), t => twice(1:3))
            if (size(p) /= 2 .or. any(p /= [7, 11])) error stop 14
            if (size(t) /= 3 .or. any(t /= [4, 6, 10])) error stop 15
        end associate
    end associate

    ! sections of size zero
    associate (p => primes(3:2), t => tags(2:1), n0 => none(:), b0 => blank(:))
        if (size(p) /= 0 .or. lbound(p, 1) /= 1 .or. ubound(p, 1) /= 0) error stop 16
        if (size(t) /= 0 .or. lbound(t, 1) /= 1 .or. ubound(t, 1) /= 0) error stop 17
        if (size(n0) /= 0 .or. lbound(n0, 1) /= 1 .or. ubound(n0, 1) /= 0) error stop 18
        if (size(b0) /= 0 .or. len(b0) /= 2 .or. sum(p) /= 0) error stop 19
    end associate
    associate (cols => grid(:, 2:1), rows => grid(2:1, :))
        if (any(shape(cols) /= [2, 0]) .or. any(shape(rows) /= [0, 3])) error stop 20
        if (any(lbound(cols) /= [1, 1]) .or. any(ubound(cols) /= [2, 0])) error stop 21
        if (any(lbound(rows) /= [1, 1]) .or. any(ubound(rows) /= [0, 3])) error stop 22
    end associate
    associate (s => track%stops(3:2))
        if (size(s) /= 0) error stop 23
    end associate
    print *, "ok"
end program
