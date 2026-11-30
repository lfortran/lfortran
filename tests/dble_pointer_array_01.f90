program dble_ptr_rank
    implicit none
    real(4), pointer :: p(:)
    allocate(p(2))
    p = 1.0_4
    call show(dble(p))
contains
    subroutine show(a)
        double precision, intent(in) :: a(:)
        if (size(a) /= 2) error stop "size"
        if (abs(a(1) - 1.0d0) > 1.0d-12) error stop "a1"
        if (abs(a(2) - 1.0d0) > 1.0d-12) error stop "a2"
        print *, "ok"
    end subroutine
end program
