program assign_format_01
    ! ASSIGN of a FORMAT label, and I/O statements that use the variable as
    ! the format (FORTRAN 77)
    implicit none
    integer :: f, g, h, i, j, k
    class(*), allocatable :: item
    real :: x
    character(len=20) :: s
    character(len=10) :: lines(3)

    assign 10 to f
10  format ("a", i3)
    write(s, f) 5
    if (s /= "a  5") error stop 1

    ! The FORMAT statement comes later, and the variable changes
    assign 20 to f
    write(s, fmt=f) 7
    if (s /= "7b") error stop 2

    do k = 1, 3
        if (k == 1) assign 10 to g
        if (k == 2) assign 20 to g
        if (k == 3) assign 30 to g
        if (k < 3) write(lines(k), g) k
        if (k == 3) write(lines(k), g) k, 1.5
    end do
    if (lines(1) /= "a  1") error stop 3
    if (lines(2) /= "2b") error stop 4
    if (lines(3) /= " 3 1.50") error stop 5

    assign 30 to g
    s = " 4 2.25"
    read(s, g, iostat=j) i, x
    if (j /= 0 .or. i /= 4 .or. x /= 2.25) error stop 6
    print g, i, x

    ! ASSIGN after the I/O statement in the source, and in a SELECT TYPE
    allocate(item, source=1)
    do k = 1, 2
        if (k == 2) then
            write(s, h) k
        else
            select type (item)
            type is (integer)
                assign 20 to h
            end select
        end if
    end do
    if (s /= "2b") error stop 8

    call sub(s)
    if (s /= "9c") error stop 7
20  format (i0, "b")
30  format (i2, f5.2)
contains
    subroutine sub(t)
        ! The same label is another FORMAT here
        character(len=*), intent(out) :: t
        integer :: f
        assign 10 to f
        write(t, f) 9
10      format (i0, "c")
    end subroutine
end program
