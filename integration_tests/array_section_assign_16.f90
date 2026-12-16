program array_section_assign_16
    implicit none

    type :: pair_t
        integer :: v
    end type pair_t

    call test_fixed_size()
    call test_allocatable()
    call test_real_inquiries()
    call test_derived_type()

contains

    subroutine test_fixed_size()
        integer :: a(5), i, j, n

        ! Whole-section inquiry intrinsic
        a = [1, 2, 3, 4, 5]
        a(:) = huge(a)
        if (any(a /= huge(0))) error stop 1

        ! Dynamic-bound section with huge(a)
        a = [1, 2, 3, 4, 5]
        j = 2
        n = 5
        a(j + 1:n) = huge(a)
        if (a(1) /= 1 .or. a(2) /= 2) error stop 2
        do i = 3, 5
            if (a(i) /= huge(0)) error stop 3
        end do

        ! Other inquiry intrinsics referencing LHS array
        a = [1, 2, 3, 4, 5]
        a(2:5) = size(a)
        if (any(a /= [1, 5, 5, 5, 5])) error stop 4

        a = [1, 2, 3, 4, 5]
        a(2:5) = lbound(a, 1)
        if (any(a /= [1, 1, 1, 1, 1])) error stop 5

        a = [1, 2, 3, 4, 5]
        a(2:5) = ubound(a, 1)
        if (any(a /= [1, 5, 5, 5, 5])) error stop 6

        a = [1, 2, 3, 4, 5]
        a(2:5) = kind(a)
        if (any(a /= [1, kind(0), kind(0), kind(0), kind(0)])) error stop 7

        a = [1, 2, 3, 4, 5]
        a(2:5) = bit_size(a)
        if (any(a /= [1, bit_size(0), bit_size(0), bit_size(0), bit_size(0)])) error stop 8

        ! Reductions referencing LHS array
        a = [1, 2, 3, 4, 5]
        a(2:5) = sum(a)
        if (any(a /= [1, 15, 15, 15, 15])) error stop 9

        a = [1, 2, 3, 4, 5]
        a(2:5) = maxval(a)
        if (any(a /= [1, 5, 5, 5, 5])) error stop 10

        a = [1, 2, 3, 4, 5]
        a(2:5) = minval(a)
        if (any(a /= [1, 1, 1, 1, 1])) error stop 11

        ! Scalar element / expression aliasing elements inside the LHS section
        a = [10, 20, 30, 40, 50]
        a(2:5) = a(3)
        if (any(a /= [10, 30, 30, 30, 30])) error stop 12

        a = [10, 20, 30, 40, 50]
        a(2:5) = a(2) + a(4)
        if (any(a /= [10, 60, 60, 60, 60])) error stop 13

        a = [10, 20, 30, 40, 50]
        a(5:2:-1) = a(4)
        if (any(a /= [10, 40, 40, 40, 40])) error stop 14
    end subroutine test_fixed_size

    subroutine test_allocatable()
        integer, allocatable :: a(:)
        integer :: i, j, n

        allocate(a(5))
        a = [1, 2, 3, 4, 5]
        j = 2
        n = 5
        a(j + 1:n) = huge(a)
        if (a(1) /= 1 .or. a(2) /= 2) error stop 21
        do i = 3, 5
            if (a(i) /= huge(0)) error stop 22
        end do

        a = [1, 2, 3, 4, 5]
        a(2:5) = size(a)
        if (any(a /= [1, 5, 5, 5, 5])) error stop 23

        a = [1, 2, 3, 4, 5]
        a(2:5) = sum(a)
        if (any(a /= [1, 15, 15, 15, 15])) error stop 24

        a = [1, 2, 3, 4, 5]
        a(2:5) = maxval(a)
        if (any(a /= [1, 5, 5, 5, 5])) error stop 25

        a = [10, 20, 30, 40, 50]
        a(2:5) = a(3)
        if (any(a /= [10, 30, 30, 30, 30])) error stop 26

        a = [10, 20, 30, 40, 50]
        a(2:5) = a(2) + a(5)
        if (any(a /= [10, 70, 70, 70, 70])) error stop 27

        ! Non-default lower bound
        deallocate(a)
        allocate(a(-1:3))
        a = [10, 20, 30, 40, 50]
        a(0:3) = lbound(a, 1)
        if (a(-1) /= 10 .or. any(a(0:3) /= -1)) error stop 28

        a = [10, 20, 30, 40, 50]
        a(0:3) = ubound(a, 1)
        if (a(-1) /= 10 .or. any(a(0:3) /= 3)) error stop 29

        a = [10, 20, 30, 40, 50]
        a(0:3) = a(1)
        if (a(-1) /= 10 .or. any(a(0:3) /= 30)) error stop 30
    end subroutine test_allocatable

    subroutine test_real_inquiries()
        real :: x(4)

        x = [1.0, 2.0, 3.0, 4.0]
        x(2:4) = huge(x)
        if (x(1) /= 1.0 .or. any(x(2:4) /= huge(0.0))) error stop 31

        x = [1.0, 2.0, 3.0, 4.0]
        x(2:4) = tiny(x)
        if (x(1) /= 1.0 .or. any(x(2:4) /= tiny(0.0))) error stop 32

        x = [1.0, 2.0, 3.0, 4.0]
        x(2:4) = epsilon(x)
        if (x(1) /= 1.0 .or. any(x(2:4) /= epsilon(0.0))) error stop 33
    end subroutine test_real_inquiries

    subroutine test_derived_type()
        type(pair_t) :: s(5)
        integer :: i

        do i = 1, 5
            s(i) = pair_t(i * 10)
        end do
        s(2:5) = s(3)
        if (s(1)%v /= 10) error stop 41
        do i = 2, 5
            if (s(i)%v /= 30) error stop 42
        end do

        do i = 1, 5
            s(i) = pair_t(i * 10)
        end do
        s(2:5) = pair_t(ubound(s, 1))
        if (s(1)%v /= 10) error stop 43
        do i = 2, 5
            if (s(i)%v /= 5) error stop 44
        end do
    end subroutine test_derived_type

end program array_section_assign_16
