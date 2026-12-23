program read_implied_do_item_01
    ! A real(16) item of a nested implied-do loop cannot be read yet.
    implicit none
    integer :: i, j, m
    real(16) :: y(2,2)
    character(len=8) :: s = ' 1 2 3 4'
    m = 2
    read(s, '(4f2.0)') ((y(i,j), i=1,m), j=1,m)
    print *, y
end program
