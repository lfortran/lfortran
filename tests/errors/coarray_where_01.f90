! A coindexed object as the target of an assignment in WHERE.
program coarray_where_01
    implicit none
    integer :: x(4)[*]
    logical :: mask(4)
    mask = [.true., .false., .true., .false.]
    where (mask) x(:)[2] = 0
end program
