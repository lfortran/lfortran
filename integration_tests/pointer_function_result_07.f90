! A scalar pointer function result as the SOURCE= of an ALLOCATE statement
! gives the allocated objects the target's value. (Not labeled gfortran:
! GFortran 15 crashes on this valid code.)
module pointer_function_result_07_m
    implicit none
    integer, target :: t = 3
contains
    function ip() result(r)
        integer, pointer :: r
        r => t
    end function
end module

program pointer_function_result_07
    use pointer_function_result_07_m
    implicit none
    integer, allocatable :: a(:), k

    allocate(a(3), source=ip())
    if (any(a /= 3)) error stop
    allocate(k, source=ip())
    if (k /= 3) error stop
    t = 5
    deallocate(a)
    allocate(a(2), source=ip())
    if (any(a /= 5)) error stop

    print *, "ok"
end program
