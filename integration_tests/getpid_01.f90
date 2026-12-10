program getpid_01
    implicit none
    integer :: pid1, pid2
    pid1 = getpid()
    if (pid1 <= 0) error stop 1
    call check_declared_getpid(pid2)
    if (pid2 /= pid1) error stop 2
    print *, "ok"
contains
    subroutine check_declared_getpid(p)
        integer, intent(out) :: p
        integer :: getpid
        p = getpid()
    end subroutine
end program
