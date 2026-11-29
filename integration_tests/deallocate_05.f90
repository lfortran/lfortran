program deallocate_05
    ! deallocating a character array that is not allocated (#16979)
    implicit none
    type :: deallocate_05_box
        character(len=4), allocatable :: s(:)
    end type
    type :: deallocate_05_dbox
        character(len=:), allocatable :: s(:)
    end type
    type(deallocate_05_box), allocatable :: z(:)
    type(deallocate_05_box) :: f(2)
    type(deallocate_05_dbox) :: d(2)
    character(len=4), allocatable :: c(:)
    character(len=:), allocatable :: e(:)
    integer :: stat

    ! null() for the component in an array of structure constructors
    allocate(z(2))
    z = [deallocate_05_box(null()), deallocate_05_box(null())]
    if (allocated(z(1)%s) .or. allocated(z(2)%s)) error stop 1

    allocate(z(1)%s(3))
    z(1)%s = "abcd"
    z = [deallocate_05_box(null()), deallocate_05_box(["wxyz", "efgh"])]
    if (allocated(z(1)%s)) error stop 2
    if (.not. allocated(z(2)%s)) error stop 3
    if (size(z(2)%s) /= 2) error stop 4
    if (z(2)%s(1) /= "wxyz" .or. z(2)%s(2) /= "efgh") error stop 5

    allocate(f(2)%s(1))
    f(2)%s = "abcd"
    f = [deallocate_05_box(null()), deallocate_05_box(null())]
    if (allocated(f(1)%s) .or. allocated(f(2)%s)) error stop 6

    allocate(character(len=3) :: d(1)%s(2))
    d(1)%s = "abc"
    d = [deallocate_05_dbox(null()), deallocate_05_dbox(null())]
    if (allocated(d(1)%s) .or. allocated(d(2)%s)) error stop 7

    ! a component of an array element
    stat = 0
    deallocate(f(1)%s, stat=stat)
    if (stat == 0) error stop 8
    allocate(f(1)%s(2))
    f(1)%s = "abcd"
    deallocate(f(1)%s, stat=stat)
    if (stat /= 0) error stop 9
    if (allocated(f(1)%s)) error stop 10

    ! a variable
    stat = 0
    deallocate(c, stat=stat)
    if (stat == 0) error stop 11
    allocate(c(2))
    c = "abcd"
    deallocate(c, stat=stat)
    if (stat /= 0) error stop 12
    if (allocated(c)) error stop 13

    stat = 0
    deallocate(e, stat=stat)
    if (stat == 0) error stop 14
    allocate(character(len=3) :: e(2))
    e = "abc"
    deallocate(e, stat=stat)
    if (stat /= 0) error stop 15
    if (allocated(e)) error stop 16

    print *, "PASS"
end program
