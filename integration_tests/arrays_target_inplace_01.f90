program arrays_target_inplace_01
    implicit none

    integer, parameter :: n = 6
    real(8), target :: a(n)
    real(8), pointer :: p(:), q(:)
    real(4), target :: s4(n)
    real(4), pointer :: d4(:)
    integer(4), target :: k4(n)
    integer(4), pointer :: i4(:)
    real(8) :: expected(n)
    integer :: i

    ! (1) TARGET local arrays updated in-place from non-pointer and TARGET arrays
    call test_target_local_inplace(n, expected)
    do i = 1, n
        if (abs(expected(i) - ((1.0d0 - 0.25d0) * real(i, 8) + real(10 * i, 8) + &
                real(100 * i, 8))) > 1.0d-12) then
            error stop 1
        end if
    end do

    ! (2) TARGET local array updated from overlapping POINTER slice
    a = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0]
    p => a(2:n)
    a(1:n-1) = a(1:n-1) + p
    if (any(abs(a - [3.0d0, 5.0d0, 7.0d0, 9.0d0, 11.0d0, 6.0d0]) > 1.0d-12)) then
        error stop 2
    end if

    ! (3) REAL(8), POINTER updated from REAL(4), POINTER and INTEGER(4), POINTER
    a = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0]
    s4 = [0.5_4, 1.5_4, 2.5_4, 3.5_4, 4.5_4, 5.5_4]
    k4 = [10, 20, 30, 40, 50, 60]
    p => a
    d4 => s4
    i4 => k4
    call update_typedisjoint_pointers(p, d4, i4)
    if (any(abs(a - [11.5d0, 23.5d0, 35.5d0, 47.5d0, 59.5d0, 71.5d0]) > 1.0d-12)) then
        error stop 4
    end if

    ! (4) REAL(8), POINTER updated from overlapping REAL(8), POINTER
    a = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0]
    p => a(2:n)
    q => a(1:n-1)
    q = q + p
    if (any(abs(a - [3.0d0, 5.0d0, 7.0d0, 9.0d0, 11.0d0, 6.0d0]) > 1.0d-12)) then
        error stop 5
    end if

    print *, "ok"

contains

    subroutine test_target_local_inplace(m, out_flx)
        integer, intent(in) :: m
        real(8), intent(out) :: out_flx(m)
        real(8), target :: catflx(m), spcflx(m)
        real(8) :: hirflx(m), lmask(m)
        integer :: idx

        do idx = 1, m
            catflx(idx) = real(idx, 8)
            hirflx(idx) = real(10 * idx, 8)
            spcflx(idx) = real(100 * idx, 8)
            lmask(idx) = 0.25d0
        end do

        catflx = (1.0d0 - lmask) * catflx + hirflx
        spcflx = spcflx + catflx
        out_flx = spcflx
    end subroutine

    subroutine update_typedisjoint_pointers(d8, r4, int4)
        real(8), pointer, intent(inout) :: d8(:)
        real(4), pointer, intent(inout) :: r4(:)
        integer(4), pointer, intent(inout) :: int4(:)
        d8 = d8 + r4
        d8 = d8 + int4
    end subroutine

end program
