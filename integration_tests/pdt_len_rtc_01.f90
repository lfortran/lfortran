! MERGE and EOSHIFT of objects of a len-parameterized type declared in the
! program, called in a BLOCK: their helpers are instantiated in the program,
! since a BLOCK cannot contain procedures, and with the types of objects
! that have their own length type parameters.
program pdt_len_rtc_01
    implicit none
    type :: vec(n)
        integer, len :: n
        integer :: a(n)
    end type
    integer :: m, i
    m = 2 + command_argument_count()
    block
        type(vec(m)) :: u, v, w, arr(3), res(3)
        u%a = 1
        v%a = 2
        w = merge(u, v, m > 1)
        if (w%n /= 2 .or. any(w%a /= 1)) error stop "merge"
        do i = 1, 3
            arr(i)%a = i
        end do
        res = eoshift(arr, 1, v)
        if (res(1)%a(1) /= 2 .or. res(3)%a(1) /= 2 .or. res(3)%n /= 2) error stop "eoshift"
    end block
    print *, "ok"
end program
