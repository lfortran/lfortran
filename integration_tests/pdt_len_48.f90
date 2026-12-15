! ALLOCATE error conditions with length type parameters (9.7.1.2): when the
! type-spec, or the SOURCE= expression, gives a length that differs from the
! nondeferred length declared for the object, "an error condition occurs", so
! STAT= becomes nonzero and ERRMSG= is assigned. Equal lengths succeed. An
! allocatable with a constant length can be allocated with no type-spec, and
! deallocating an unallocated object gives a nonzero STAT= (9.7.3.2).
module pdt_len_48_m
    implicit none
    type :: cell(n)
        integer, len :: n
        real :: w(n)
    end type
contains
    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function
end module

program pdt_len_48
    use pdt_len_48_m
    implicit none
    type(cell(3)), allocatable :: x, y
    type(cell(4)) :: four
    type(cell(3)) :: three
    integer :: ist
    character(len=200) :: msg

    ! A constant length needs no type-spec
    allocate(x)
    if (x%n /= 3 .or. size(x%w) /= 3) error stop "x without type-spec"
    deallocate(x)

    ! A type-spec with the same length is fine
    ist = -1
    allocate(cell(rt(3)) :: x, stat=ist)
    if (ist /= 0) error stop "equal type-spec length failed"
    if (x%n /= 3) error stop "x%n"
    deallocate(x)

    ! A type-spec with a different length is an error condition
    ist = 0
    msg = "unchanged"
    allocate(cell(rt(4)) :: y, stat=ist, errmsg=msg)
    if (ist == 0) error stop "type-spec length mismatch not detected"
    if (msg == "unchanged") error stop "errmsg not assigned"

    ! A SOURCE= with a different length is an error condition
    four%w = 1.0
    ist = 0
    msg = "unchanged"
    if (allocated(y)) deallocate(y)
    allocate(y, source=four, stat=ist, errmsg=msg)
    if (ist == 0) error stop "source length mismatch not detected"
    if (msg == "unchanged") error stop "errmsg not assigned for source"

    ! A SOURCE= with the same length succeeds and copies the value
    three%w = [1.0, 2.0, 3.0]
    if (allocated(y)) deallocate(y)
    allocate(y, source=three, stat=ist)
    if (ist /= 0) error stop "equal source length failed"
    if (any(y%w /= [1.0, 2.0, 3.0])) error stop "y%w"

    ! Deallocating an unallocated object
    deallocate(y)
    ist = 0
    deallocate(y, stat=ist)
    if (ist == 0) error stop "deallocate of unallocated object not detected"
    print *, "ok"
end program
