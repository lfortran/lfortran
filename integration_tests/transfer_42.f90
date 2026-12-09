program transfer_42
    implicit none
    type :: t
        integer(4), pointer :: iarr(:) => null()
        real(8), pointer :: rarr(:) => null()
    end type
    type(t) :: x
    integer :: i
    integer(4) :: expected(4)
    integer(8) :: packed_i8
    integer(4) :: halves(2)

    allocate(x%iarr(4), x%rarr(4))
    expected = [5, 6, 5, 6]
    x%iarr = expected

    ! Scalar transfer of smaller type (i32) into larger type (f64) inside a loop
    do i = 1, 4
        x%rarr(i) = transfer(x%iarr(i), x%rarr(1))
    end do

    ! Scalar transfer of larger type (f64) back into smaller type (i32) inside a loop
    x%iarr = 0
    do i = 1, 4
        x%iarr(i) = transfer(x%rarr(i), x%iarr(1))
    end do

    if (any(x%iarr /= expected)) error stop 1

    ! Array-result transfer of larger scalar (i64) into smaller elements (i32(2))
    packed_i8 = transfer([123_4, 456_4], packed_i8)
    halves = transfer(packed_i8, halves)
    if (halves(1) /= 123 .or. halves(2) /= 456) error stop 2

    deallocate(x%iarr, x%rarr)
    print *, "ok"
end program
