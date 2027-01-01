program opt_level_03
    implicit none
    integer :: a(4), i

    a = [1, 2, 3, 4]
    i = 5
    ! Under -O2, runtime array bounds checking remains enabled by default.
    print *, a(i)
end program
