program optional_23
    implicit none
    call check_rank2()
    call check_rank3()
    call check_allocated()
    print *, "ok"
contains
    subroutine check_rank2()
        real, allocatable :: a(:)
        logical :: is_present
        call rank2(a, is_present)
        if (is_present) error stop 1
    end subroutine

    subroutine check_rank3()
        real, allocatable :: a(:)
        logical :: is_present
        call rank3(a, is_present)
        if (is_present) error stop 2
    end subroutine

    subroutine check_allocated()
        real, allocatable :: a(:)
        logical :: is_present
        allocate(a(4))
        a = [1.0, 2.0, 3.0, 4.0]
        call rank2(a, is_present)
        if (.not. is_present) error stop 3
    end subroutine

    subroutine rank2(x, is_present)
        real, optional :: x(2,2)
        logical, intent(out) :: is_present
        is_present = present(x)
        if (present(x)) then
            if (abs(x(2,2) - 4.0) > 1e-6) error stop 4
        end if
    end subroutine

    subroutine rank3(x, is_present)
        real, optional :: x(2,2,2)
        logical, intent(out) :: is_present
        is_present = present(x)
    end subroutine
end program
