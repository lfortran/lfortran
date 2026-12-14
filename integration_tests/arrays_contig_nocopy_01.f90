module arrays_contig_nocopy_01_mod
    implicit none
contains
    subroutine scale_explicit(a, n)
        integer, intent(in) :: n
        real(8), intent(inout) :: a(n)
        integer :: i
        do i = 1, n
            a(i) = a(i) * 2.0d0 + 1.0d0
        end do
    end subroutine

    subroutine add_explicit(a, b, n)
        integer, intent(in) :: n
        real(8), intent(inout) :: a(n)
        real(8), intent(in) :: b(n)
        integer :: i
        do i = 1, n
            a(i) = a(i) + b(i)
        end do
    end subroutine

    subroutine dispatch_single(a)
        real(8), intent(inout) :: a(:)
        if (is_contiguous(a)) then
            call scale_explicit(a, size(a))
        else
            a = a * 2.0d0 + 1.0d0
        end if
    end subroutine

    subroutine dispatch_flag_chain(a, b)
        real(8), intent(inout) :: a(:)
        real(8), intent(in) :: b(:)
        logical :: ok
        ok = .true.
        if (ok) ok = is_contiguous(a)
        if (ok) ok = is_contiguous(b)
        if (ok) then
            call add_explicit(a, b, size(a))
        else
            a = a + b
        end if
    end subroutine
end module

program arrays_contig_nocopy_01
    use arrays_contig_nocopy_01_mod
    implicit none
    real(8) :: x(8), y(8)
    integer :: i

    do i = 1, 8
        x(i) = real(i, 8)
        y(i) = real(10 * i, 8)
    end do

    call dispatch_single(x)
    do i = 1, 8
        if (abs(x(i) - (2.0d0 * real(i, 8) + 1.0d0)) > 1.0d-12) error stop 1
    end do

    ! Non-contiguous slice must take the else branch cleanly
    call dispatch_single(x(1:8:2))
    do i = 1, 8, 2
        if (abs(x(i) - (4.0d0 * real(i, 8) + 3.0d0)) > 1.0d-12) error stop 2
    end do

    call dispatch_flag_chain(x, y)
    if (abs(x(1) - 17.0d0) > 1.0d-12) error stop 3
    if (abs(x(2) - 25.0d0) > 1.0d-12) error stop 4

    ! Non-contiguous slice in flag chain
    call dispatch_flag_chain(x(1:8:2), y(1:8:2))
    if (abs(x(1) - 27.0d0) > 1.0d-12) error stop 5

    print *, "ok"
end program
