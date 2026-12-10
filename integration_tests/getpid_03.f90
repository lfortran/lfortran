! Test calling GNU GETPID via `integer, external :: getpid` under
! --mangle-underscore-external (as in Quantum ESPRESSO EPW), and typed
! intrinsic call `integer :: getpid` under --implicit-interface.
program getpid_03
    implicit none
    integer, external :: getpid
    integer :: pid1, pid2, pid3

    pid1 = getpid()
    pid2 = getpid()
    if (pid1 <= 0) error stop 1
    if (pid2 /= pid1) error stop 2

    call check_typed(pid3)
    if (pid3 /= pid1) error stop 3

    print *, pid1
contains
    subroutine check_typed(p)
        integer, intent(out) :: p
        integer :: getpid
        p = getpid()
    end subroutine
end program
