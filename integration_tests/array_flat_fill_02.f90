program array_flat_fill_02
    ! A scalar assigned to a whole SAVE allocatable array of a procedure,
    ! whose allocation has a shape known at compile time, so that it is
    ! stored as a fixed-size array.
    implicit none
    integer :: k
    do k = 1, 3
        call fill_real(k)
        call fill_integer(k)
    end do
    print *, "PASS"
contains
    subroutine fill_real(k)
        integer, intent(in) :: k
        real(8), allocatable, save :: w(:,:,:,:)
        integer, save :: first = 0
        if (first == 0) then
            first = 1
            allocate(w(2,2,2,2))
            w = 0.0d0
        end if
        w(1,1,1,1) = w(1,1,1,1) + 1.0d0
        if (abs(w(1,1,1,1) - real(k, 8)) > 1d-12) error stop "w(1,1,1,1)"
        if (abs(sum(w) - real(k, 8)) > 1d-12) error stop "sum(w)"
    end subroutine

    subroutine fill_integer(k)
        integer, intent(in) :: k
        integer, allocatable, save :: b(:,:)
        allocate(b(3,4))
        b = k
        if (any(b /= k)) error stop "b"
        if (sum(b) /= 12*k) error stop "sum(b)"
        deallocate(b)
    end subroutine
end program array_flat_fill_02
