program arrays_reshape_67
    implicit none
    real(8), allocatable :: a(:,:)
    allocate(a(3, 2))
    a = -99.0d0
    call fill(a(1:2, :))
    if (any(abs(a(:, 1) - [1.0d0, 2.0d0, -99.0d0]) > 1.0d-14)) error stop 1
    if (any(abs(a(:, 2) - [3.0d0, 4.0d0, -99.0d0]) > 1.0d-14)) error stop 2
    print *, "ok"
contains
    subroutine fill(t)
        real(8), intent(out) :: t(:,:)
        t = 0.0d0
        t = reshape(get_vals(size(t)), shape(t))
    end subroutine

    function get_vals(n) result(v)
        integer, intent(in) :: n
        real(8) :: v(n)
        integer :: i
        do i = 1, n
            v(i) = real(i, 8)
        end do
    end function
end program
