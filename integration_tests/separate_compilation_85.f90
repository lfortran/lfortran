program separate_compilation_85
    use separate_compilation_85a, only: t_a, reset_poly, reset_static
    use separate_compilation_85b, only: t_b
    implicit none

    type(t_a) :: a
    class(t_a), allocatable :: p

    allocate(a%x(3))
    a%x = [1, 2, 3]
    a%val = 99
    call reset_static(a)
    if (allocated(a%x)) error stop 1

    allocate(a%x(2))
    a%x = [4, 5]
    a%val = 42
    call reset_poly(a)
    if (allocated(a%x)) error stop 2
    if (a%val /= 10) error stop 3

    allocate(t_b :: p)
    select type (p)
    type is (t_b)
        allocate(p%x(2), p%y(3))
        p%x = [1, 2]
        p%y = [3, 4, 5]
        p%val = 77
        p%bval = 88
    class default
        error stop 4
    end select

    call reset_poly(p)
    select type (p)
    type is (t_b)
        if (allocated(p%x)) error stop 5
        if (allocated(p%y)) error stop 6
        if (p%val /= 10) error stop 7
        if (p%bval /= 20) error stop 8
    class default
        error stop 9
    end select

    print *, "ok"
end program
