module allocatable_polymorphic_assign_09_m
    implicit none
    type :: t
        class(*), allocatable :: a(:)
    end type
contains
    ! x has the dynamic type integer and the values vals
    subroutine check_int(x, vals, code)
        class(*), intent(in) :: x(:)
        integer, intent(in) :: vals(:), code
        if (size(x) /= size(vals)) error stop code
        select type (x)
        type is (integer)
            if (any(x /= vals)) error stop code + 1
        class default
            error stop code + 2
        end select
    end subroutine

    subroutine assign_component(lhs, rhs)
        class(t), intent(inout) :: lhs
        class(t), intent(in) :: rhs
        lhs%a = rhs%a
    end subroutine

    subroutine assign_selected(lhs, rhs)
        type(t), intent(inout) :: lhs
        class(*), intent(in) :: rhs
        select type (rhs)
        type is (t)
            lhs%a = rhs%a
        class default
            error stop 99
        end select
    end subroutine
end module

program allocatable_polymorphic_assign_09
    ! lfortran/lfortran#17010: intrinsic assignment from a class(*)
    ! allocatable array that may refer to the variable (a component of an
    ! associate name, a pointer or the variable itself) is evaluated into a
    ! temporary, which takes the dynamic type and shape of the expression.
    use allocatable_polymorphic_assign_09_m
    implicit none
    type(t), target :: x
    type(t) :: y, w
    type(t), pointer :: p
    class(*), allocatable :: v(:)

    allocate(x%a, source=[1, 2])

    associate (z => x)
        y%a = z%a
    end associate
    call check_int(y%a, [1, 2], 10)

    ! An allocated variable of another shape and dynamic type
    deallocate(y%a)
    allocate(y%a, source=[1.5, 2.5, 3.5])
    associate (z => x)
        y%a = z%a
    end associate
    call check_int(y%a, [1, 2], 20)

    ! The same shape and dynamic type
    x%a = [3, 4]
    associate (z => x)
        y%a = z%a
    end associate
    call check_int(y%a, [3, 4], 30)

    p => x
    w%a = p%a
    call check_int(w%a, [3, 4], 40)

    call assign_component(w, y)
    call check_int(w%a, [3, 4], 50)

    deallocate(w%a)
    call assign_selected(w, x)
    call check_int(w%a, [3, 4], 60)

    allocate(v, source=[5, 6, 7])
    v = v(2:3)
    call check_int(v, [6, 7], 70)

    print *, "ok"
end program
