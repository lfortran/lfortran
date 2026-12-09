program dble_01
    implicit none
    complex(8), allocatable :: ca(:), ca2(:,:)
    complex(8), pointer :: cp(:)
    real(4), allocatable :: ra(:)
    real(4), pointer :: rp(:)
    real(8), allocatable :: da(:), out1(:)
    integer, allocatable :: ia(:)
    integer, pointer :: ip(:)

    allocate(ca(2), ca2(2, 2), cp(2), ra(2), rp(2), da(2), out1(2), ia(2), ip(2))

    ca = [(1.0d0, 2.0d0), (3.0d0, 4.0d0)]
    ca2 = reshape([(1.0d0, 10.0d0), (2.0d0, 20.0d0), &
                   (3.0d0, 30.0d0), (4.0d0, 40.0d0)], [2, 2])
    cp = [(5.0d0, 6.0d0), (7.0d0, 8.0d0)]
    ra = [1.5_4, 2.5_4]
    rp = [3.5_4, 4.5_4]
    da = [9.0d0, 10.0d0]
    ia = [11, 12]
    ip = [13, 14]

    out1 = dble(ca)
    if (any(abs(out1 - [1.0d0, 3.0d0]) > 1.0d-12)) error stop "assign dble(ca)"

    call check_explicit(dble(ca), 2, [1.0d0, 3.0d0])
    call check_assumed(dble(ca), [1.0d0, 3.0d0])
    call check_explicit_2d(dble(ca2), 2, 2, reshape([1.0d0, 2.0d0, 3.0d0, 4.0d0], [2, 2]))
    call check_assumed(dble(cp), [5.0d0, 7.0d0])

    call check_assumed(dble(ra), [1.5d0, 2.5d0])
    call check_assumed(dble(rp), [3.5d0, 4.5d0])
    call check_assumed(dble(da), [9.0d0, 10.0d0])

    call check_assumed(dble(ia), [11.0d0, 12.0d0])
    call check_assumed(dble(ip), [13.0d0, 14.0d0])
    call check_assumed(dfloat(ia), [11.0d0, 12.0d0])
    call check_assumed(dfloat(ip), [13.0d0, 14.0d0])
    call check_assumed_r4(float(ia), [11.0_4, 12.0_4])
    call check_assumed_r4(float(ip), [13.0_4, 14.0_4])

    deallocate(cp, rp, ip)
    print *, "ok"

contains

    subroutine check_explicit(x, n, expected)
        integer, intent(in) :: n
        real(8), intent(in) :: x(n), expected(n)
        if (any(abs(x - expected) > 1.0d-12)) error stop "check_explicit"
    end subroutine

    subroutine check_explicit_2d(x, m, n, expected)
        integer, intent(in) :: m, n
        real(8), intent(in) :: x(m, n), expected(m, n)
        if (any(abs(x - expected) > 1.0d-12)) error stop "check_explicit_2d"
    end subroutine

    subroutine check_assumed(x, expected)
        real(8), intent(in) :: x(:), expected(:)
        if (size(x) /= size(expected)) error stop "check_assumed size"
        if (any(abs(x - expected) > 1.0d-12)) error stop "check_assumed"
    end subroutine

    subroutine check_assumed_r4(x, expected)
        real(4), intent(in) :: x(:), expected(:)
        if (size(x) /= size(expected)) error stop "check_assumed_r4 size"
        if (any(abs(x - expected) > 1.0e-6_4)) error stop "check_assumed_r4"
    end subroutine

end program
