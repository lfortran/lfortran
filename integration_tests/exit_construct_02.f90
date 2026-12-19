! EXIT with the name of a SELECT TYPE construct leaves that construct.
program exit_construct_02
    implicit none
    class(*), allocatable :: u
    integer :: i, r
    allocate(u, source=7)
    r = 0
    do i = 1, 3
        st: select type (u)
        type is (real)
            r = r + 1000
        type is (integer)
            if (i == 2) exit st
            r = r + 1
        end select st
        r = r + 10
    end do
    if (r /= 32) error stop 1
    print *, "ok"
end program
