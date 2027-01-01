! Internal procedures of the main program with a large DATA array, called and
! passed as an argument in a parallel region.
program openmp_148
    implicit none
    integer :: i, s
    s = 0
    !$omp parallel do reduction(+:s)
    do i = 1, 8
        s = s + table(i)
    end do
    if (s /= 24) error stop 1
    s = 0
    !$omp parallel do reduction(+:s)
    do i = 1, 8
        s = s + apply(table, i)
    end do
    if (s /= 24) error stop 2
contains
    integer function table(i)
        integer, intent(in) :: i
        integer :: a(300000)
        data a /300000*3/
        table = a(i)
    end function

    integer function apply(f, i)
        interface
            integer function f(i)
                integer, intent(in) :: i
            end function
        end interface
        integer, intent(in) :: i
        apply = f(i)
    end function
end program
