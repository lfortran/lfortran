! Standalone POINTER statement on typed data objects without --implicit-interface (#15290)
program pointer_stmt_04
    implicit none

    type :: box
        integer :: val
    end type

    integer :: x
    integer, target :: t
    pointer :: x

    integer y
    pointer y

    pointer :: z
    integer :: z

    real(8), dimension(:) :: a
    pointer :: a
    real(8), target :: arr(3)

    type(box) :: b
    pointer :: b
    type(box), target :: bt

    t = 4
    x => t
    if (.not. associated(x, t)) error stop
    if (x /= 4) error stop

    y => t
    if (y /= 4) error stop
    y = 7
    if (t /= 7 .or. x /= 7) error stop

    z => t
    if (z /= 7) error stop

    arr = [1.0d0, 2.0d0, 3.0d0]
    a => arr
    if (.not. associated(a, arr)) error stop
    if (abs(sum(a) - 6.0d0) > 1.0d-12) error stop

    bt%val = 42
    b => bt
    if (.not. associated(b, bt)) error stop
    if (b%val /= 42) error stop

    print *, "ok"
end program
