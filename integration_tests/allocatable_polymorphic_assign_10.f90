module allocatable_polymorphic_assign_10_m
    implicit none
    type :: t
        class(*), allocatable :: a(:)
    end type
    type :: o
        type(t) :: b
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
end module

program allocatable_polymorphic_assign_10
    ! lfortran/lfortran#17010: intrinsic assignment to an allocated
    ! class(*) array of the shape and dynamic type of a value that may
    ! refer to it, which is evaluated into a temporary first.
    use allocatable_polymorphic_assign_10_m
    implicit none
    type(t), target :: x
    type(t) :: y
    type(t), pointer :: p
    type(o) :: ox, oy
    class(*), allocatable :: v(:)

    allocate(x%a, source=[1, 2, 3, 4])
    allocate(y%a, source=[0, 0, 0, 0])
    associate (z => x)
        y%a = z%a
    end associate
    call check_int(y%a, [1, 2, 3, 4], 10)

    p => x
    y%a = p%a(4:1:-1)
    call check_int(y%a, [4, 3, 2, 1], 20)

    deallocate(y%a)
    allocate(y%a, source=[0, 0])
    associate (z => x)
        y%a = z%a(2:3)
    end associate
    call check_int(y%a, [2, 3], 30)

    associate (z => x)
        y%a = z%a([4, 1])
    end associate
    call check_int(y%a, [4, 1], 40)

    allocate(v, source=[1, 2, 3])
    v = v([3, 1, 2])
    call check_int(v, [3, 1, 2], 50)
    v = v(3:1:-1)
    call check_int(v, [2, 1, 3], 60)
    v = cshift(v, 1)
    call check_int(v, [1, 3, 2], 70)

    allocate(ox%b%a, source=[9, 8])
    allocate(oy%b%a, source=[0, 0])
    associate (z => ox)
        oy%b%a = z%b%a
    end associate
    call check_int(oy%b%a, [9, 8], 80)

    print *, "ok"
end program
