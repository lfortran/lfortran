module arrays_contig_dispatch_01_mod
    implicit none
contains
    subroutine axpy_opt(n, a, x, y, z)
        integer, intent(in) :: n
        real(8), intent(in) :: a(3)
        real(8), intent(in) :: x(:)
        real(8), intent(inout) :: y(:)
        real(8), intent(inout), optional :: z(:, :)
        integer :: i
        do i = 1, n
            y(i) = y(i) + a(1) * x(i)
        end do
        if (present(z)) then
            z(1, 1) = z(1, 1) + a(2)
        end if
    end subroutine
end module

program arrays_contig_dispatch_01
    use arrays_contig_dispatch_01_mod
    implicit none
    abstract interface
        subroutine axpy_iface(n, a, x, y, z)
            integer, intent(in) :: n
            real(8), intent(in) :: a(3)
            real(8), intent(in) :: x(:)
            real(8), intent(inout) :: y(:)
            real(8), intent(inout), optional :: z(:, :)
        end subroutine
    end interface
    procedure(axpy_iface), pointer :: fp
    real(8) :: a(3), x(8), y(8), z(4, 4)

    fp => axpy_opt
    a = [2.0d0, 5.0d0, 0.0d0]
    x = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0, 7.0d0, 8.0d0]
    y = 10.0d0
    z = 1.0d0

    ! Contiguous call through procedure pointer with absent optional
    call fp(8, a, x, y)
    if (any(abs(y - [12.0d0, 14.0d0, 16.0d0, 18.0d0, 20.0d0, 22.0d0, 24.0d0, 26.0d0]) > 1.0d-14)) error stop 1

    ! Contiguous call through procedure pointer with present optional
    call fp(8, a, x, y, z)
    if (abs(z(1, 1) - 6.0d0) > 1.0d-14) error stop 2

    ! Non-contiguous (strided) call through procedure pointer
    y = 0.0d0
    call fp(4, a, x(1:8:2), y(1:8:2), z(1:4:2, 1:4:2))
    if (abs(y(1) - 2.0d0) > 1.0d-14 .or. abs(y(3) - 6.0d0) > 1.0d-14) error stop 3
    if (abs(y(5) - 10.0d0) > 1.0d-14 .or. abs(y(7) - 14.0d0) > 1.0d-14) error stop 4
    if (abs(z(1, 1) - 11.0d0) > 1.0d-14) error stop 5

    print *, "ok"
end program
