! A procedure that nullifies a module pointer changes module state, so a
! caller must not assume that the pointer is unchanged by the call.
module nullify_09_m
    implicit none
    integer, pointer :: p => null()
    integer, target :: t1 = 1, t2 = 2
contains
    subroutine clear()
        nullify(p)
    end subroutine
end module

program nullify_09
    use nullify_09_m
    implicit none
    integer :: n, tot
    tot = 0
    do n = 1, 10
        p => t1
        if (.not. associated(p)) error stop 1
        tot = tot + p
        call clear()
        if (associated(p)) error stop 2
        p => t2
        tot = tot + p
        call clear()
        if (associated(p)) error stop 3
    end do
    if (tot /= 30) error stop 4
    print *, tot
end program
