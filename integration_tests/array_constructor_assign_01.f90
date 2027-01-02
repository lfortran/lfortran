program array_constructor_assign_01
    use iso_fortran_env, only: real64
    implicit none

    call test_left_shift_allocatable()
    call test_left_shift_fixed()
    call test_left_shift_non_default_lbound()
    call test_stride_shift()
    call test_right_shift()
    call test_reverse()
    call test_rotation()
    call test_non_aliasing()
    call test_where_and_associate()
    call test_common_equivalence()
    call test_empty_slice()
    print *, "ok"

contains

    subroutine test_left_shift_allocatable()
        integer, parameter :: m = 16, n = 200
        real(real64), allocatable :: a(:)
        integer :: i
        real(real64) :: ck, expected_ck

        allocate(a(m))
        a = 1.0_real64
        ck = 0.0_real64
        do i = 1, n
            a = [a(2:m), real(i, real64)]
            ck = ck + a(1)
        end do

        ! First m-1 iterations contribute 1.0 each; remaining contribute 1..(n-m+1)
        expected_ck = real(m - 1, real64) + &
            real(n - m + 1, real64) * real(n - m + 2, real64) / 2.0_real64
        if (abs(ck - expected_ck) > 1.0e-12_real64) error stop 1
        do i = 1, m
            if (abs(a(i) - real(n - m + i, real64)) > 1.0e-12_real64) error stop 2
        end do
    end subroutine

    subroutine test_left_shift_fixed()
        integer, parameter :: m = 6
        integer :: a(m), i
        a = [10, 20, 30, 40, 50, 60]
        do i = 1, 3
            a = [a(2:m), 60 + 10 * i]
        end do
        if (any(a /= [40, 50, 60, 70, 80, 90])) error stop 3
    end subroutine

    subroutine test_left_shift_non_default_lbound()
        integer, allocatable :: a(:)
        allocate(a(5:10))
        a = [5, 6, 7, 8, 9, 10]
        a = [a(6:10), 11]
        if (lbound(a, 1) /= 5 .or. ubound(a, 1) /= 10) error stop 4
        if (any(a /= [6, 7, 8, 9, 10, 11])) error stop 5
    end subroutine

    subroutine test_stride_shift()
        integer, allocatable :: a(:), b(:)
        allocate(a(6), b(3))
        a = [1, 2, 3, 4, 5, 6]
        b = [100, 200, 300]
        a = [a(2:6:2), b]
        if (any(a /= [2, 4, 6, 100, 200, 300])) error stop 6
    end subroutine

    subroutine test_right_shift()
        integer, parameter :: m = 6
        integer, allocatable :: a(:)
        integer :: i
        allocate(a(m))
        a = [1, 2, 3, 4, 5, 6]
        do i = 1, 3
            a = [10 * i, a(1:m-1)]
        end do
        if (any(a /= [30, 20, 10, 1, 2, 3])) error stop 7
    end subroutine

    subroutine test_reverse()
        integer, parameter :: m = 6
        integer, allocatable :: a(:)
        allocate(a(m))
        a = [1, 2, 3, 4, 5, 6]
        a = [a(m:1:-1)]
        if (any(a /= [6, 5, 4, 3, 2, 1])) error stop 8
    end subroutine

    subroutine test_rotation()
        integer, parameter :: m = 6
        integer, allocatable :: a(:)
        allocate(a(m))
        a = [1, 2, 3, 4, 5, 6]
        a = [a(3:m), a(1:2)]
        if (any(a /= [3, 4, 5, 6, 1, 2])) error stop 9
        a = [a(2:m), a(1)]
        if (any(a /= [4, 5, 6, 1, 2, 3])) error stop 10
    end subroutine

    subroutine test_non_aliasing()
        integer, parameter :: m = 5
        integer, allocatable :: a(:), b(:)
        allocate(a(m), b(m))
        b = [10, 20, 30, 40, 50]
        a = [b(2:m), 60]
        if (any(a /= [20, 30, 40, 50, 60])) error stop 11
    end subroutine

    subroutine test_where_and_associate()
        integer, allocatable :: a(:)
        logical :: mask(4)
        allocate(a(4))
        a = [1, 2, 3, 4]
        mask = [.true., .false., .true., .false.]
        where (mask)
            a = [a(2:4), 99]
        end where
        if (any(a /= [2, 2, 4, 4])) error stop 12

        a = [1, 2, 3, 4]
        associate (p => a)
            a = [99, p(1:3)]
        end associate
        if (any(a /= [99, 1, 2, 3])) error stop 13
    end subroutine

    subroutine test_common_equivalence()
        integer :: a(4), b(4)
        common /blk_arr_ctor_01/ a
        equivalence (a(1), b(1))
        a = [1, 2, 3, 4]
        a = [99, b(1:3)]
        if (any(a /= [99, 1, 2, 3])) error stop 14
    end subroutine

    subroutine test_empty_slice()
        integer, allocatable :: a(:), b(:)
        allocate(a(3), b(3))
        a = [1, 2, 3]
        b = [10, 20, 30]
        a = [a(4:3), b]
        if (any(a /= [10, 20, 30])) error stop 15
    end subroutine

end program array_constructor_assign_01
