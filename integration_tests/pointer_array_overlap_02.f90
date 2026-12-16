! Test pointer/target array assignment aliasing across array-of-structs
! component sections, whole-array ALLOCATABLE TARGET LHS, struct-component
! sections on RHS, scalar element broadcasts, FunctionCall / transpose,
! vector subscripts, WHERE constructs, ASSOCIATE selectors, and disjoint
! element types (Fortran 2018 10.2.1.3).
program pointer_array_overlap_02
    implicit none

    type :: item_t
        integer :: v = 0
    end type

    integer :: i, j
    real, target :: t(8)
    real, pointer :: p1(:), p2(:)
    real, allocatable, target :: at(:)
    type(item_t), target :: ts(5)
    type(item_t), pointer :: ps(:), ps1(:), ps2(:)
    integer, target :: m(4, 4), it(8)
    integer, pointer :: q1(:,:), q2(:,:)
    integer :: expected_m(4, 4)
    integer :: idx(7), idx2(7)
    logical :: mask(7)

    ! 1. Array-of-structs component sections
    do i = 1, 5
        ts(i)%v = i
    end do
    ps => ts
    ts(2:5)%v = ps(1:4)%v
    if (any(ts%v /= [1, 1, 2, 3, 4])) error stop 1

    do i = 1, 5
        ts(i)%v = i
    end do
    ps => ts(2:5)
    ps%v = ts(1:4)%v
    if (any(ts%v /= [1, 1, 2, 3, 4])) error stop 2

    do i = 1, 5
        ts(i)%v = i
    end do
    ps1 => ts(1:4)
    ps2 => ts(2:5)
    ps2%v = ps1%v
    if (any(ts%v /= [1, 1, 2, 3, 4])) error stop 3

    ! 2. Whole-array ALLOCATABLE, TARGET LHS
    allocate(at(8))
    at = [(real(i), i = 1, 8)]
    p1 => at(8:1:-1)
    at = p1
    if (any(at /= [8.0, 7.0, 6.0, 5.0, 4.0, 3.0, 2.0, 1.0])) error stop 4

    at = [(real(i), i = 1, 8)]
    p1 => at(8:1:-1)
    at = p1 * 2.0
    if (any(at /= [16.0, 14.0, 12.0, 10.0, 8.0, 6.0, 4.0, 2.0])) error stop 5
    deallocate(at)

    ! 3. Scalar element broadcast from overlapping pointer
    t = [(real(i), i = 1, 8)]
    p1 => t(1:7)
    p2 => t(2:8)
    p2 = p1(2) + 1.0
    if (any(t /= [1.0, 3.0, 3.0, 3.0, 3.0, 3.0, 3.0, 3.0])) error stop 8

    t = [(real(i), i = 1, 8)]
    p1 => t(1:7)
    t(2:8) = p1(3) + 1.0
    if (any(t /= [1.0, 4.0, 4.0, 4.0, 4.0, 4.0, 4.0, 4.0])) error stop 9

    ! 5. IntrinsicArrayFunction (transpose) and FunctionCall with aliased target
    do j = 1, 4
        do i = 1, 4
            m(i, j) = 10 * j + i
        end do
    end do
    expected_m = m
    expected_m(2:4, 2:4) = transpose(m(1:3, 1:3))
    q1 => m(1:3, 1:3)
    q2 => m(2:4, 2:4)
    q2 = transpose(q1)
    if (any(m /= expected_m)) error stop 10

    t = [(real(i), i = 1, 8)]
    p1 => t(1:7)
    p2 => t(2:8)
    p2 = add_one(p1)
    if (any(t /= [1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0])) error stop 11

    ! 6. Vector subscripts on LHS
    t = [(real(i), i = 1, 8)]
    p1 => t(1:7)
    idx = [2, 3, 4, 5, 6, 7, 8]
    t(idx) = p1
    if (any(t /= [1.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0])) error stop 12

    t = [(real(i), i = 1, 8)]
    p1 => t(1:7)
    p2 => t(2:8)
    idx2 = [1, 2, 3, 4, 5, 6, 7]
    p2(idx2) = p1
    if (any(t /= [1.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0])) error stop 13

    ! 7. Inside WHERE construct
    t = [(real(i), i = 1, 8)]
    p1 => t(1:7)
    p2 => t(2:8)
    mask = [.true., .true., .false., .true., .true., .true., .true.]
    where (mask)
        p2 = p1
    end where
    if (any(t /= [1.0, 1.0, 2.0, 4.0, 4.0, 5.0, 6.0, 7.0])) error stop 14

    ! 8. ASSOCIATE selectors bound to pointer / target
    t = [(real(i), i = 1, 8)]
    p1 => t(1:7)
    p2 => t(2:8)
    associate (a => p2)
        a = p1
    end associate
    if (any(t /= [1.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0])) error stop 15

    t = [(real(i), i = 1, 8)]
    p1 => t(1:7)
    associate (b => t(2:8))
        b = p1
    end associate
    if (any(t /= [1.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0])) error stop 16

    ! 9. Disjoint element types (real pointer vs integer target)
    it = [(i, i = 1, 8)]
    t = [(real(i), i = 1, 8)]
    p1 => t(1:8)
    p1 = real(it) * 2.0
    if (any(t /= [2.0, 4.0, 6.0, 8.0, 10.0, 12.0, 14.0, 16.0])) error stop 17

    print *, "ok"
contains
    function add_one(x) result(res)
        real, intent(in) :: x(:)
        real :: res(size(x))
        res = x + 1.0
    end function add_one
end program pointer_array_overlap_02
