program runtime_check_array_index_01
    implicit none
    integer, allocatable :: a(:)
    integer :: i
    allocate(a(4))
    do i = 1, 4
        a(i) = i
    end do
    i = 2
    if (a(i) /= 2) error stop
end program
