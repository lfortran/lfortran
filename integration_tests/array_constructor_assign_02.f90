program array_constructor_assign_02
    use iso_fortran_env, only: real64
    implicit none

    call test_grow_and_shrink()
    call test_unallocated_target()
    call test_same_size_shift_realloc()
    print *, "ok"

contains

    subroutine test_grow_and_shrink()
        integer, allocatable :: a(:)
        allocate(a(3))
        a = [1, 2, 3]
        a = [a, 4]
        if (size(a) /= 4) error stop 1
        if (any(a /= [1, 2, 3, 4])) error stop 2

        a = [a(2:4)]
        if (size(a) /= 3) error stop 3
        if (any(a /= [2, 3, 4])) error stop 4
    end subroutine

    subroutine test_unallocated_target()
        integer, allocatable :: a(:), b(:)
        allocate(b(4))
        b = [10, 20, 30, 40]
        a = [b(2:4), 50]
        if (.not. allocated(a)) error stop 5
        if (size(a) /= 4) error stop 6
        if (any(a /= [20, 30, 40, 50])) error stop 7
    end subroutine

    subroutine test_same_size_shift_realloc()
        integer, parameter :: m = 8, n = 50
        real(real64), allocatable :: a(:)
        integer :: i
        allocate(a(m))
        a = 0.0_real64
        do i = 1, n
            a = [a(2:m), real(i, real64)]
        end do
        if (size(a) /= m) error stop 8
        do i = 1, m
            if (abs(a(i) - real(n - m + i, real64)) > 1.0e-12_real64) error stop 9
        end do
    end subroutine

end program array_constructor_assign_02
