! GETPID is a GNU extension intrinsic returning the current process ID.
program getpid_02
    implicit none
    integer :: pid1, pid2, pid3

    pid1 = getpid()
    if (pid1 <= 0) error stop 1

    call check_intrinsic(pid2)
    if (pid2 /= pid1) error stop 2

    call check_typed_intrinsic(pid3)
    if (pid3 /= pid1) error stop 3

    print *, pid1
contains
    subroutine check_intrinsic(p)
        integer, intent(out) :: p
        intrinsic :: getpid
        p = getpid()
    end subroutine

    subroutine check_typed_intrinsic(p)
        integer, intent(out) :: p
        integer :: getpid
        intrinsic :: getpid
        p = getpid()
    end subroutine
end program
