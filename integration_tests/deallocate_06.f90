program deallocate_06
    ! deallocating a character scalar that is not allocated (#16978)
    implicit none
    type :: deallocate_06_box
        character(len=:), allocatable :: d
        character(len=3), allocatable :: f
    end type
    character(len=:), allocatable :: s
    character(len=5), allocatable :: g
    character(len=3), pointer :: c
    character(len=:), pointer :: q
    type(deallocate_06_box) :: b(2)
    integer :: stat

    stat = 0
    deallocate(s, stat=stat)
    if (stat == 0) error stop 1
    s = "abc"
    deallocate(s, stat=stat)
    if (stat /= 0) error stop 2
    if (allocated(s)) error stop 3
    s = ""
    deallocate(s, stat=stat)
    if (stat /= 0) error stop 4

    stat = 0
    deallocate(g, stat=stat)
    if (stat == 0) error stop 5
    allocate(g)
    g = "hello"
    deallocate(g, stat=stat)
    if (stat /= 0) error stop 6

    nullify(c, q)
    stat = 0
    deallocate(c, stat=stat)
    if (stat == 0) error stop 7
    allocate(c)
    c = "xyz"
    deallocate(c, stat=stat)
    if (stat /= 0) error stop 8
    stat = 0
    deallocate(q, stat=stat)
    if (stat == 0) error stop 9
    allocate(character(len=4) :: q)
    deallocate(q, stat=stat)
    if (stat /= 0) error stop 10

    stat = 0
    deallocate(b(2)%d, stat=stat)
    if (stat == 0) error stop 11
    stat = 0
    deallocate(b(1)%f, stat=stat)
    if (stat == 0) error stop 12
    b(2)%d = "abcd"
    deallocate(b(2)%d, stat=stat)
    if (stat /= 0) error stop 13
    b = [deallocate_06_box(null(), null()), deallocate_06_box("xy", "pqr")]
    if (allocated(b(1)%d) .or. allocated(b(1)%f)) error stop 14
    if (b(2)%d /= "xy" .or. b(2)%f /= "pqr") error stop 15

    call drop(s, stat)
    if (stat == 0) error stop 16
    s = "abc"
    call drop(s, stat)
    if (stat /= 0) error stop 17

    print *, "PASS"
contains
    subroutine drop(x, st)
        character(len=:), allocatable, intent(inout) :: x
        integer, intent(out) :: st
        deallocate(x, stat=st)
    end subroutine
end program
