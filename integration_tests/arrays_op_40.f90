program arrays_op_40
    ! Scalar function calls on the RHS of array assignments must be evaluated
    ! once per assignment rather than once per element of the target array.
    implicit none
    integer :: a(10), b(10), idx(3), cnt
    integer, allocatable :: big(:)
    cnt = 0
    b = 10
    idx = [2, 5, 8]

    a = next_val()
    if (cnt /= 1) error stop 1
    if (any(a /= 1)) error stop 2

    a = b + next_val()
    if (cnt /= 2) error stop 3
    if (any(a /= 12)) error stop 4

    a(1:5) = next_val()
    if (cnt /= 3) error stop 5
    if (any(a(1:5) /= 3)) error stop 6

    a(idx) = next_val()
    if (cnt /= 4) error stop 7
    if (any(a(idx) /= 4)) error stop 8

    a = 2 * next_val() + 1
    if (cnt /= 5) error stop 9
    if (any(a /= 11)) error stop 10

    allocate(big(65536))
    big = next_val()
    if (cnt /= 6) error stop 11
    if (big(1) /= 6 .or. big(65536) /= 6) error stop 12

    print *, "ok"
contains
    integer function next_val()
        cnt = cnt + 1
        next_val = cnt
    end function
end program
