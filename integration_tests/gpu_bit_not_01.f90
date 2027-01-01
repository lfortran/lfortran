module gpu_bit_not_01_m
    ! NOT, and the intrinsics whose implementation contains it, in a kernel
    use, intrinsic :: iso_fortran_env, only: int16, int32
    implicit none

contains

    pure subroutine masks(w, s, n, r, t)
        integer(int32), intent(in) :: w(:), n(:)
        integer(int16), intent(in) :: s(:)
        integer(int32), intent(out) :: r(:, :)
        integer(int16), intent(out) :: t(:)
        integer :: i
        do concurrent (i = 1:size(w))
            r(1, i) = not(w(i))
            r(2, i) = iand(w(i), not(255))
            r(3, i) = ibits(w(i), 0, n(i))
            r(4, i) = maskr(n(i))
            r(5, i) = ibclr(w(i), 3)
            r(6, i) = not(w(i) + 1)/2
            t(i) = not(s(i))
        end do
    end subroutine

end module

program gpu_bit_not_01
    use, intrinsic :: iso_fortran_env, only: int16, int32
    use gpu_bit_not_01_m, only: masks
    implicit none
    integer, parameter :: m = 33
    integer(int32) :: w(m), n(m), r(6, m), low
    integer(int16) :: s(m), t(m)
    integer :: i

    do i = 1, m
        w(i) = 123456789*(mod(i, 3) - 1) + 1001*i
        s(i) = int(100*i - 1700, int16)
        n(i) = i - 1            ! 0 to 32
    end do
    call masks(w, s, n, r, t)
    do i = 1, m
        ! -x - 1 has the bits of not(x)
        if (r(1, i) /= -w(i) - 1) error stop 1
        if (r(2, i) /= w(i) - modulo(w(i), 256)) error stop 2
        if (n(i) == 32) then
            if (r(3, i) /= w(i)) error stop 3
            if (r(4, i) /= -1) error stop 4
        else
            low = int(modulo(int(w(i), 8), 2_8**n(i)), int32)
            if (r(3, i) /= low) error stop 5
            if (r(4, i) /= int(2_8**n(i) - 1, int32)) error stop 6
        end if
        low = modulo(w(i), 16)
        if (r(5, i) /= w(i) - merge(8, 0, low >= 8)) error stop 7
        if (r(6, i) /= (-w(i) - 2)/2) error stop 8
        if (t(i) /= -s(i) - 1) error stop 9
    end do
    print *, "ok"
end program
