program where_37
    use iso_fortran_env, only: int8
    implicit none

    call test_allocatable_reductions()
    call test_shape_changing_intrinsics()
    call test_nested_and_elsewhere()
    call test_nondefault_logical_kind()
    call test_fixed_size_arrays()
    call test_loop_changing_shapes()
    call test_function_with_intrinsic_arg()

contains

    subroutine test_allocatable_reductions()
        real, allocatable :: a(:,:,:), b(:,:)
        logical, allocatable :: m3(:,:,:)
        integer :: d

        allocate(a(2, 3, 4), b(2, 3), m3(2, 3, 4))
        a = 1.0
        a(1, 2, :) = -1.0
        a(2, 3, 1:3) = -2.0

        ! sum with compile-time dim in split WHERE (section targets in both branches)
        where (sum(a, dim=3) > 0.0)
            b(:,:) = 1.0
        elsewhere
            b(:,:) = 0.0
        end where
        if (abs(b(1, 1) - 1.0) > 1e-6) error stop 1
        if (abs(b(1, 2) - 0.0) > 1e-6) error stop 2
        if (abs(b(2, 3) - 0.0) > 1e-6) error stop 3
        if (abs(b(2, 1) - 1.0) > 1e-6) error stop 4

        ! maxval with runtime dim
        d = 3
        b = -1.0
        where (maxval(a, dim=d) > 0.0)
            b(:,:) = 2.0
        elsewhere
            b(:,:) = -2.0
        end where
        if (abs(b(1, 1) - 2.0) > 1e-6) error stop 5
        if (abs(b(1, 2) - (-2.0)) > 1e-6) error stop 6
        if (abs(b(2, 3) - 2.0) > 1e-6) error stop 7

        ! bare any(..., dim=3) and negated .not. any(..., dim=3)
        m3 = .false.
        m3(1, 2, 3) = .true.
        m3(2, 1, 2) = .true.
        where (any(m3, dim=3))
            b(:,:) = 10.0
        elsewhere
            b(:,:) = 20.0
        end where
        if (abs(b(1, 2) - 10.0) > 1e-6) error stop 8
        if (abs(b(2, 1) - 10.0) > 1e-6) error stop 9
        if (abs(b(1, 1) - 20.0) > 1e-6) error stop 10

        where (.not. any(m3, dim=3))
            b(:,:) = 30.0
        elsewhere
            b(:,:) = 40.0
        end where
        if (abs(b(1, 2) - 40.0) > 1e-6) error stop 11
        if (abs(b(1, 1) - 30.0) > 1e-6) error stop 12
    end subroutine

    subroutine test_shape_changing_intrinsics()
        real, allocatable :: mat(:,:), b(:,:), v(:), v1(:), v2(:), c(:), A2(:,:), B2(:,:)

        ! Non-square transpose: (3, 2) -> (2, 3)
        allocate(mat(3, 2), b(2, 3))
        mat = reshape([1.0, -1.0, 2.0, -2.0, 3.0, -3.0], [3, 2])
        where (transpose(mat) > 0.0)
            b(:,:) = 1.0
        elsewhere
            b(:,:) = 0.0
        end where
        if (abs(b(1, 1) - 1.0) > 1e-6) error stop 20
        if (abs(b(1, 2) - 0.0) > 1e-6) error stop 21
        if (abs(b(1, 3) - 1.0) > 1e-6) error stop 22
        if (abs(b(2, 1) - 0.0) > 1e-6) error stop 23
        if (abs(b(2, 2) - 1.0) > 1e-6) error stop 24
        if (abs(b(2, 3) - 0.0) > 1e-6) error stop 25

        ! reshape: rank 1 -> rank 2 and same-rank (3, 2) -> (2, 3)
        allocate(v(6))
        v = [1.0, -1.0, 2.0, -2.0, 3.0, -3.0]
        where (reshape(v, [2, 3]) > 0.0)
            b(:,:) = 3.0
        elsewhere
            b(:,:) = 4.0
        end where
        if (abs(b(1, 1) - 3.0) > 1e-6) error stop 26
        if (abs(b(2, 1) - 4.0) > 1e-6) error stop 27
        if (abs(b(1, 2) - 3.0) > 1e-6) error stop 28
        if (abs(b(2, 3) - 4.0) > 1e-6) error stop 29

        where (reshape(mat, [2, 3]) > 0.0)
            b(:,:) = 5.0
        elsewhere
            b(:,:) = 6.0
        end where
        if (abs(b(1, 1) - 5.0) > 1e-6) error stop 30
        if (abs(b(2, 1) - 6.0) > 1e-6) error stop 31

        ! spread: rank 1 -> rank 2
        allocate(v1(2), v2(3))
        v1 = [1.0, -1.0]
        v2 = [2.0, -2.0, 3.0]
        where (spread(v1, dim=2, ncopies=3) > 0.0)
            b(:,:) = 7.0
        elsewhere
            b(:,:) = 8.0
        end where
        if (any(abs(b(1, :) - 7.0) > 1e-6)) error stop 32
        if (any(abs(b(2, :) - 8.0) > 1e-6)) error stop 33

        ! pack: size-changing 1D
        allocate(c(3))
        where (pack(v, v > 0.0) > 1.5)
            c(:) = 9.0
        elsewhere
            c(:) = 1.0
        end where
        if (abs(c(1) - 1.0) > 1e-6) error stop 34
        if (abs(c(2) - 9.0) > 1e-6) error stop 35
        if (abs(c(3) - 9.0) > 1e-6) error stop 36

        ! matmul: (2, 4) * (4, 3) -> (2, 3)
        allocate(A2(2, 4), B2(4, 3))
        A2 = 1.0
        B2 = 1.0
        B2(:, 2) = -1.0
        where (matmul(A2, B2) > 0.0)
            b(:,:) = 11.0
        elsewhere
            b(:,:) = 12.0
        end where
        if (any(abs(b(:, 1) - 11.0) > 1e-6)) error stop 37
        if (any(abs(b(:, 2) - 12.0) > 1e-6)) error stop 38
        if (any(abs(b(:, 3) - 11.0) > 1e-6)) error stop 39

        ! ArrayConstructor: [v1, v2] has size 5
        deallocate(c)
        allocate(c(5))
        where ([v1, v2] > 0.0)
            c(:) = 13.0
        elsewhere
            c(:) = 14.0
        end where
        if (abs(c(1) - 13.0) > 1e-6) error stop 40
        if (abs(c(2) - 14.0) > 1e-6) error stop 41
        if (abs(c(3) - 13.0) > 1e-6) error stop 42
        if (abs(c(4) - 14.0) > 1e-6) error stop 43
        if (abs(c(5) - 13.0) > 1e-6) error stop 44
    end subroutine

    subroutine test_nested_and_elsewhere()
        real, allocatable :: a(:,:,:), b(:,:), x(:,:), y(:,:)

        allocate(a(2, 3, 4), b(2, 3))
        a = -1.0
        a(1, 1, :) = 2.0
        a(2, 2, 1) = 1.0   ! sum = -2.0 <= 0, maxval = 1.0 > 0
        b = 0.0

        where (sum(a, dim=3) > 0.0)
            b(:,:) = 1.0
        elsewhere (maxval(a, dim=3) > 0.0)
            b(:,:) = 2.0
        elsewhere
            b(:,:) = 3.0
        end where
        if (abs(b(1, 1) - 1.0) > 1e-6) error stop 50
        if (abs(b(2, 2) - 2.0) > 1e-6) error stop 51
        if (abs(b(1, 2) - 3.0) > 1e-6) error stop 52

        ! Nested WHERE whose mask uses transpose of an array updated earlier in outer WHERE
        allocate(x(2, 2), y(2, 2))
        x = reshape([1.0, -1.0, -1.0, 1.0], [2, 2])
        y = 0.0
        where (transpose(x) > 0.0)
            x(:,:) = 5.0
            where (transpose(x) > 2.0)
                y(:,:) = 7.0
            elsewhere
                y(:,:) = 8.0
            end where
        elsewhere
            y(:,:) = 9.0
        end where
        if (abs(y(1, 1) - 7.0) > 1e-6) error stop 53
        if (abs(y(2, 2) - 7.0) > 1e-6) error stop 54
        if (abs(y(1, 2) - 9.0) > 1e-6) error stop 55
        if (abs(y(2, 1) - 9.0) > 1e-6) error stop 56
    end subroutine

    subroutine test_nondefault_logical_kind()
        logical(int8), allocatable :: m3(:,:,:)
        real, allocatable :: b(:,:)

        allocate(m3(2, 3, 2), b(2, 3))
        m3 = .false._int8
        m3(1, 3, 2) = .true._int8
        m3(2, 2, 1) = .true._int8

        where (any(m3, dim=3))
            b(:,:) = 1.0
        elsewhere
            b(:,:) = -1.0
        end where
        if (abs(b(1, 3) - 1.0) > 1e-6) error stop 60
        if (abs(b(2, 2) - 1.0) > 1e-6) error stop 61
        if (abs(b(1, 1) - (-1.0)) > 1e-6) error stop 62
    end subroutine

    subroutine test_fixed_size_arrays()
        real :: fa(2, 3, 4), fb(2, 3), fmat(3, 2)

        fa = 1.0
        fa(2, 1, :) = -1.0
        where (sum(fa, dim=3) > 0.0)
            fb(:,:) = 1.0
        elsewhere
            fb(:,:) = 0.0
        end where
        if (abs(fb(2, 1) - 0.0) > 1e-6) error stop 70
        if (abs(fb(1, 1) - 1.0) > 1e-6) error stop 71

        fmat = reshape([-1.0, 2.0, -3.0, 4.0, -5.0, 6.0], [3, 2])
        where (transpose(fmat) > 0.0)
            fb(:,:) = 2.0
        elsewhere
            fb(:,:) = -2.0
        end where
        if (abs(fb(1, 1) - (-2.0)) > 1e-6) error stop 72
        if (abs(fb(1, 2) - 2.0) > 1e-6) error stop 73
        if (abs(fb(2, 1) - 2.0) > 1e-6) error stop 74
        if (abs(fb(2, 3) - 2.0) > 1e-6) error stop 75
    end subroutine

    subroutine test_loop_changing_shapes()
        real, allocatable :: a(:,:,:), b(:,:)
        integer :: iter

        do iter = 1, 2
            if (allocated(a)) deallocate(a, b)
            if (iter == 1) then
                allocate(a(2, 3, 2), b(2, 3))
            else
                allocate(a(3, 2, 4), b(3, 2))
            end if
            a = 1.0
            a(1, 1, :) = -1.0
            where (sum(a, dim=3) > 0.0)
                b(:,:) = real(iter)
            elsewhere
                b(:,:) = -real(iter)
            end where
            if (abs(b(1, 1) - (-real(iter))) > 1e-6) error stop 80
            if (abs(b(2, 2) - real(iter)) > 1e-6) error stop 81
        end do
    end subroutine

    function scale_arr(x) result(res)
        real, intent(in) :: x(:,:)
        real :: res(size(x, 1), size(x, 2))
        res = x * 2.0
    end function

    subroutine test_function_with_intrinsic_arg()
        real, allocatable :: a(:,:,:), b(:,:)
        allocate(a(2, 3, 4), b(2, 3))
        a = 1.0
        a(2, 2, :) = -1.0
        where (scale_arr(sum(a, dim=3)) > 0.0)
            b(:,:) = 1.0
        elsewhere
            b(:,:) = 0.0
        end where
        if (abs(b(2, 2) - 0.0) > 1e-6) error stop 90
        if (abs(b(1, 1) - 1.0) > 1e-6) error stop 91
    end subroutine

end program
