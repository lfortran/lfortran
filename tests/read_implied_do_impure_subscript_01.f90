program read_implied_do_impure_subscript_01
    ! The section c(:, next()) is kept as a section in the implied-do loop:
    ! reading it element by element would call next() once per element
    ! instead of once per iteration.
    implicit none
    integer :: i, n, calls
    real :: c(3,2)
    character(len=20) :: s = '1 2 3 4 5 6'
    calls = 0
    n = 2
    read(s, *) (c(:, next()), i=1,n)
    print *, calls, c
contains
    integer function next()
        calls = calls + 1
        next = calls
    end function
end program
