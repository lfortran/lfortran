module warning_options_01_mod
    implicit none
contains
    integer function counter()
        ! Implicit save: reported as a warning, not as an error
        integer :: n = 0
        n = n + 1
        counter = n
    end function counter
end module warning_options_01_mod

program warning_options_01
    use warning_options_01_mod, only: counter
    implicit none
    integer :: i, n
    do i = 1, 3
        n = counter()
    end do
    print *, n
    ! Style suggestions are never promoted to errors
    if (n .ne. 3) error stop
end program warning_options_01
