! A SAVE statement for a variable does not apply to a component with the same
! name of a type that is defined in the procedure: the component of every new
! object is initialized, and deallocated with the object.
module save_59_m
    implicit none
contains
    ! Leaves freed memory that is not zero
    subroutine use_heap()
        integer, allocatable :: filler(:)
        integer :: i
        do i = 1, 6
            allocate(filler(4*10**i))
            filler = -1
            if (sum(filler) /= -4*10**i) error stop 1
            deallocate(filler)
        end do
    end subroutine

    integer function work(n) result(total)
        integer, intent(in) :: n
        integer, allocatable :: values(:)
        integer :: calls = 0, i
        type :: cell
            integer :: id
            integer, allocatable :: values(:)
            integer :: calls = 5
            character(:), allocatable :: text
        end type
        character(:), allocatable :: text
        type(cell), allocatable :: cells(:)
        type(cell) :: one
        save values, calls, text

        calls = calls + 1
        if (.not. allocated(values)) allocate(values(3))
        values = calls
        text = "saved"
        if (allocated(one%values) .or. allocated(one%text)) error stop 2
        if (one%calls /= 5) error stop 3
        allocate(cells(n))
        do i = 1, n
            if (allocated(cells(i)%values)) error stop 4
            if (allocated(cells(i)%text)) error stop 5
            if (cells(i)%calls /= 5) error stop 6
            allocate(cells(i)%values(3))
            cells(i)%values = [0, 0, 1]
            cells(i)%text = "cell"
            cells(i)%calls = 6
        end do
        one = cells(n)
        if (size(one%values) /= 3 .or. one%text /= "cell") error stop 7
        total = 0
        do i = 1, n
            total = total + sum(cells(i)%values)
        end do
        if (any(values /= calls)) error stop 8
    end function
end module

program save_59
    use save_59_m
    implicit none
    integer :: i
    do i = 1, 5
        call use_heap()
        if (work(1000*i) /= 1000*i) error stop 9
    end do
    print *, "ok"
end program
