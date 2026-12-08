! DIMENSION statement before type declaration under `implicit none`,
! including with `--std=f23`, in a main program, a standalone procedure,
! and procedures inheriting `implicit none` from a host module (#16169).
module attr_dim_08_mod
    implicit none
contains

    subroutine assumed_shape(b)
        dimension b(:)
        integer :: b
        if (size(b) /= 3) error stop
        if (any(b /= [10, 20, 30])) error stop
    end subroutine assumed_shape

    subroutine explicit_shape(b, n)
        integer :: n
        dimension b(n)
        integer :: b
        if (size(b) /= n) error stop
        if (b(1) /= 10 .or. b(3) /= 30) error stop
    end subroutine explicit_shape

    subroutine assumed_size(b)
        dimension b(*)
        integer :: b
        if (b(2) /= 20) error stop
    end subroutine assumed_size

    subroutine local_automatic(n)
        integer :: n
        dimension c(n)
        integer :: c
        c = 7
        c(2) = 9
        if (size(c) /= n) error stop
        if (c(1) /= 7 .or. c(2) /= 9) error stop
    end subroutine local_automatic

    subroutine char_assumed_shape(s)
        dimension s(:)
        character(len=*) :: s
        if (size(s) /= 2) error stop
        if (len(s) /= 2) error stop
        if (s(1) /= 'ab' .or. s(2) /= 'cd') error stop
    end subroutine char_assumed_shape

end module attr_dim_08_mod

program attr_dim_08
    use attr_dim_08_mod
    implicit none
    dimension b(3)
    integer :: b
    character(len=2) :: s(2)

    b = 1
    if (size(b) /= 3) error stop
    if (any(b /= 1)) error stop

    b = [10, 20, 30]
    call assumed_shape(b)
    call explicit_shape(b, 3)
    call assumed_size(b)
    call local_automatic(2)

    s = ['ab', 'cd']
    call char_assumed_shape(s)

    call proc_with_own_implicit_none(b)
    print *, b
contains
    subroutine proc_with_own_implicit_none(a)
        implicit none
        dimension a(:)
        integer :: a
        if (size(a) /= 3) error stop
        if (a(3) /= 30) error stop
    end subroutine proc_with_own_implicit_none
end program attr_dim_08
