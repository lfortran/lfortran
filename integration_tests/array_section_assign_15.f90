program array_section_assign_15
    implicit none
    integer :: a(2, 2), b(3), c(3)
    complex :: z(4)
    real :: r(4), r2(4)

    ! Assigning scalar-returning intrinsic array functions to array sections
    b = [1, 5, 3]
    a = 0
    a(:,:) = maxval(b)
    if (any(a /= 5)) error stop

    ! Self-referencing whole-array assignment from scalar reduction
    b = sum(b)
    if (any(b /= 9)) error stop

    ! Self-referencing array section assignment from scalar reduction
    c = [2, 7, 4]
    c(1:2) = maxval(c)
    if (any(c /= [7, 7, 4])) error stop

    ! Whole-array assignment from scalar reduction (non-aliasing)
    a = minval(c)
    if (any(a /= 4)) error stop

    ! Issue #14245: reduction over complex array section real part to real section
    z = cmplx([1.0, 2.0, 3.0, 4.0], [1.0, 2.0, 3.0, 4.0])
    r = [1.0, 2.0, 3.0, 4.0]
    r(1:2) = maxval(z(3:4)%re)
    if (any(r /= [4.0, 4.0, 3.0, 4.0])) error stop

    r2 = [1.0, 2.0, 3.0, 4.0]
    r2(1:2) = sum(z(3:4)%re)
    if (any(r2 /= [7.0, 7.0, 3.0, 4.0])) error stop

    print *, "ok"
end program
