! EXIT with the name of an ASSOCIATE construct, or of a SELECT CASE construct
! that has only CASE DEFAULT, leaves that construct.
program exit_construct_01
    implicit none
    integer :: i, k, n, r
    r = 0
    do i = 1, 3
        a1: associate (x => i)
            if (x == 2) exit a1
            r = r + 1
        end associate a1
        r = r + 10
        s1: select case (i)
        case default
            if (i == 3) exit s1
            r = r + 100
        end select s1
        r = r + 1000
    end do
    if (r /= 3232) error stop 1
    n = 4

    ! EXIT of the outer ASSOCIATE from an inner one leaves both.
    r = 0
    o1: associate (y => n)
        n1: associate (z => y)
            if (z == 4) exit o1
            r = r + 1
        end associate n1
        r = r + 10
    end associate o1
    if (r /= 0) error stop 2

    ! EXIT of the inner ASSOCIATE leaves only that one.
    k = 0
    o2: associate (y => n)
        n2: associate (z => y)
            if (z == 4) exit n2
            k = k + 1
        end associate n2
        k = k + 10
    end associate o2
    if (k /= 10) error stop 3
    print *, "ok"
end program
