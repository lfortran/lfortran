! C-backend-compatible multi-member COMMON/EQUIVALENCE cases including
! aligned complex(4) and complex(8) members (F2023 8.10.3).
program equivalence_53
    implicit none
    call test_2d_and_reversed()
    call test_aligned_complex()
    print *, "ok"
contains

    subroutine test_2d_and_reversed()
        integer, parameter :: n = 3
        real :: xpt(0:n), ypt(0:n)
        common /eq53_ezdat/ xpt, ypt
        real :: prodat(0:n, 2)
        equivalence (prodat(0, 1), xpt), (prodat(0, 2), ypt)

        real :: x2(-1:2), y2(-1:2)
        common /eq53_rev/ x2, y2
        real :: mat(-1:2, 2)
        equivalence (y2, mat(-1, 2)), (x2, mat(-1, 1))

        xpt = [1.0, 2.0, 3.0, 4.0]
        ypt = [5.0, 6.0, 7.0, 8.0]
        if (any(prodat(:, 1) /= [1.0, 2.0, 3.0, 4.0])) error stop 1
        if (any(prodat(:, 2) /= [5.0, 6.0, 7.0, 8.0])) error stop 2
        prodat(2, 2) = 22.0
        if (ypt(2) /= 22.0) error stop 3

        mat(:, 1) = [10.0, 20.0, 30.0, 40.0]
        mat(:, 2) = [50.0, 60.0, 70.0, 80.0]
        if (any(x2 /= [10.0, 20.0, 30.0, 40.0])) error stop 4
        if (any(y2 /= [50.0, 60.0, 70.0, 80.0])) error stop 5
    end subroutine

    subroutine test_aligned_complex()
        real(8) :: a8
        complex(8) :: z8
        common /eq53_c8/ a8, z8
        real(8) :: arr8(3)
        equivalence (a8, arr8(1)), (z8, arr8(2))

        real(4) :: a4
        complex(4) :: z4
        common /eq53_c4/ a4, z4
        real(4) :: arr4(3)
        equivalence (a4, arr4(1)), (z4, arr4(2))

        arr8 = 0.0d0
        a8 = 1.5d0
        z8 = (2.5d0, 3.5d0)
        if (arr8(1) /= 1.5d0 .or. arr8(2) /= 2.5d0 .or. arr8(3) /= 3.5d0) error stop 6
        arr8(3) = 7.5d0
        if (aimag(z8) /= 7.5d0) error stop 7

        arr4 = 0.0
        a4 = 4.0
        z4 = (5.0, 6.0)
        if (arr4(1) /= 4.0 .or. arr4(2) /= 5.0 .or. arr4(3) /= 6.0) error stop 8
        arr4(2) = 8.0
        if (real(z4) /= 8.0) error stop 9
    end subroutine

end program
