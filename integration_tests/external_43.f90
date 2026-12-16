! External procedures named like intrinsics (elemental, array, conversion,
! subroutine) must not replace intrinsics in other program units of the same
! file where the name is not established as external (F2023 15.5.5.4 p2).

integer function sign(i)
    implicit none
    integer, intent(in) :: i
    sign = i + 41
end function sign

integer function dble(i)
    implicit none
    integer, intent(in) :: i
    dble = i * 10
end function dble

recursive integer function nint(i) result(r)
    implicit none
    integer, intent(in) :: i
    if (i <= 0) then
        r = 0
    else
        r = i + nint(i - 1)
    end if
end function nint

subroutine mvbits(a)
    implicit none
    integer, intent(inout) :: a
    a = a + 100
end subroutine mvbits

subroutine aint(a)
    implicit none
    integer, intent(out) :: a
    a = 77
end subroutine aint

module external_43_m
    implicit none
    real(8), parameter :: p_sign = sign(3.0d0, -1.0d0)
contains
    real(8) function use_intrinsics(x, a, k, n_out, bits_out)
        real(8), intent(in) :: x
        real(8), intent(in) :: a(:)
        integer, intent(in) :: k
        integer, intent(out) :: n_out, bits_out
        real(8) :: t
        n_out = nint(x)
        bits_out = 0
        call mvbits(15, 0, 2, bits_out, 1)
        call cpu_time(t)
        if (t < -1.0d0) error stop "cpu_time failed"
        use_intrinsics = sign(x, -1.0d0) + sum(a) + dble(k) + aint(x)
    end function use_intrinsics
end module external_43_m

integer function sum(i)
    implicit none
    integer, intent(in) :: i
    sum = i + 41
end function sum

integer function cpu_time(i)
    implicit none
    integer, intent(in) :: i
    cpu_time = i + 5
end function cpu_time

subroutine external_43_other(x, r)
    implicit none
    real(8), intent(in) :: x
    real(8), intent(out) :: r
    r = sign(x, -1.0d0) + sum([1.0d0, 2.0d0])
end subroutine external_43_other

program external_43
    use external_43_m, only: p_sign, use_intrinsics
    implicit none
    interface
        integer function sign(i)
            integer, intent(in) :: i
        end function sign
        integer function sum(i)
            integer, intent(in) :: i
        end function sum
        integer function dble(i)
            integer, intent(in) :: i
        end function dble
        integer function nint(i)
            integer, intent(in) :: i
        end function nint
        subroutine mvbits(a)
            integer, intent(inout) :: a
        end subroutine mvbits
        subroutine aint(a)
            integer, intent(out) :: a
        end subroutine aint
        integer function cpu_time(i)
            integer, intent(in) :: i
        end function cpu_time
        subroutine external_43_other(x, r)
            real(8), intent(in) :: x
            real(8), intent(out) :: r
        end subroutine external_43_other
    end interface

    real(8) :: res, other_res
    integer :: n_out, bits_out, mv_val, aint_val

    if (abs(p_sign - (-3.0d0)) > 1.0d-12) error stop 1

    res = use_intrinsics(2.7d0, [1.0d0, 2.0d0, 3.0d0], 4, n_out, bits_out)
    ! -2.7 + 6.0 + 4.0 + 2.0 = 9.3
    if (abs(res - 9.3d0) > 1.0d-12) error stop 2
    if (n_out /= 3) error stop 3
    if (bits_out /= 6) error stop 4

    call external_43_other(5.0d0, other_res)
    if (abs(other_res - (-2.0d0)) > 1.0d-12) error stop 5

    if (sign(1) /= 42) error stop 6
    if (sum(10) /= 51) error stop 7
    if (dble(3) /= 30) error stop 8
    if (nint(4) /= 10) error stop 9

    mv_val = 5
    call mvbits(mv_val)
    if (mv_val /= 105) error stop 10

    call aint(aint_val)
    if (aint_val /= 77) error stop 11

    if (cpu_time(7) /= 12) error stop 12

    print *, "ok"
end program external_43
