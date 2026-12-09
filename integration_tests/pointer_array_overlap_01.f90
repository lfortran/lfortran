! Test that an array assignment between two pointers into overlapping
! parts of the same target, or between a pointer and the target it points
! into, evaluates the whole right-hand side before defining any element of
! the left-hand side (F2018 10.2.1.3), instead of updating in place.
program pointer_array_overlap_01
    implicit none
    integer :: i
    real, target :: t(8)
    real, pointer :: p1(:), p2(:)
    type :: dv_t
        integer :: v = 0
    end type
    type(dv_t), target :: ts(5)
    type(dv_t), pointer :: ps(:)

    ! (1) p2 => t(2:8), p1 => t(1:7): p2 = p1 shifts t(1:7) into t(2:8)
    p1 => t(1:7)
    p2 => t(2:8)
    t = [(real(i), i = 1, 8)]
    p2 = p1
    do i = 1, 7
        if (abs(t(i+1) - real(i)) > 1.0e-12) error stop 1
    end do

    ! (2) An expression reading one pointer: every element is doubled once
    t = [(real(i), i = 1, 8)]
    p2 = p1 * 2
    do i = 1, 7
        if (abs(t(i+1) - 2.0*real(i)) > 1.0e-12) error stop 2
    end do

    ! (3) A section of each pointer
    t = [(real(i), i = 1, 8)]
    p2(1:3) = p1(1:3) + 10
    do i = 1, 3
        if (abs(t(i+1) - (real(i) + 10.0)) > 1.0e-12) error stop 3
    end do
    do i = 5, 8
        if (abs(t(i) - real(i)) > 1.0e-12) error stop 3
    end do

    ! (4) A pointer section assigned from the target it points into
    t = [(real(i), i = 1, 8)]
    p1 => t
    t(2:8) = p1(1:7)
    do i = 1, 7
        if (abs(t(i+1) - real(i)) > 1.0e-12) error stop 4
    end do

    ! (5) The target section assigned to an overlapping pointer
    t = [(real(i), i = 1, 8)]
    p1 => t(2:8)
    p1 = t(1:7)
    do i = 1, 7
        if (abs(t(i+1) - real(i)) > 1.0e-12) error stop 5
    end do

    ! (6) An expression reading a pointer, stored into the target section
    t = [(real(i), i = 1, 8)]
    p1 => t(1:7)
    t(2:8) = p1 * 2
    do i = 1, 7
        if (abs(t(i+1) - 2.0*real(i)) > 1.0e-12) error stop 6
    end do

    ! (7) Arrays of a derived type, one side a pointer to the other's target
    do i = 1, 5
        ts(i)%v = i
    end do
    ps => ts
    ts(2:5) = ps(1:4)
    do i = 1, 4
        if (ts(i+1)%v /= i) error stop 7
    end do

    print *, "OK"
end program pointer_array_overlap_01
