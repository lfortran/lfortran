program read_implied_do_bound_01
    ! The bound ubound(t(k)%a, 1) of the inner loop uses k, which this READ
    ! defines, so it cannot be read as one data transfer yet.
    implicit none
    type :: tt
        integer, allocatable :: a(:)
    end type
    type(tt) :: t(2)
    integer :: i, j, k, m, y(4,2)
    character(len=10) :: s = '2 1 2 3 4'
    allocate(t(1)%a(4), t(2)%a(2))
    m = 2
    k = 1
    y = 0
    read(s, '(5i2)') k, ((y(i,j), i=1,ubound(t(k)%a,1)), j=1,m)
    print *, k, y
end program
