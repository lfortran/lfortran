program read_implied_do_item_01
    ! A pointer component in a nested implied-do loop cannot be read yet.
    implicit none
    type :: t
        integer, pointer :: k
    end type
    type(t) :: y(2,2)
    integer :: i, j, m
    character(len=8) :: s = ' 1 2 3 4'
    m = 2
    do j = 1, m
        do i = 1, m
            allocate(y(i,j)%k)
        end do
    end do
    read(s, '(4i2)') ((y(i,j)%k, i=1,m), j=1,m)
    print *, y(1,1)%k, y(2,1)%k, y(1,2)%k, y(2,2)%k
end program
