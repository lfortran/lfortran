! Pointer assignment with length type parameters (10.2.2.3). A pointer with a
! deferred length takes the length of each target. A pointer with a fixed
! length may point to a deferred-length pointer associated with a target of the
! same length. NULL(), NULLIFY and ASSOCIATED. A pointer to an array section of
! PDT objects, and a bounds-remapping pointer p(1:2,1:3) => a rank-1 array.
module pdt_len_56_m
    implicit none
    type :: item(n)
        integer, len :: n
        integer :: v(n)
    end type
contains
    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function

    integer function total(x)
        type(item(*)), intent(in) :: x
        total = sum(x%v)
    end function
end module

program pdt_len_56
    use pdt_len_56_m
    implicit none
    type(item(4)), target :: t4, arr(6)
    type(item(9)), target :: t9
    type(item(:)), pointer :: p, sec(:), grid(:, :)
    type(item(4)), pointer :: q
    integer :: i

    t4%v = [1, 2, 3, 4]
    t9%v = 1
    do i = 1, 6
        arr(i)%v = i
    end do

    p => null()
    if (associated(p)) error stop "p associated after => null()"
    p => t4
    if (.not. associated(p, t4)) error stop "p not associated with t4"
    if (p%n /= 4 .or. total(p) /= 10) error stop "p => t4"
    p => t9
    if (p%n /= 9 .or. total(p) /= 9) error stop "p => t9"
    p%v(9) = 5
    if (t9%v(9) /= 5) error stop "p does not alias t9"

    ! A fixed-length pointer to a deferred-length pointer of the same length
    p => t4
    q => p
    if (.not. associated(q, t4)) error stop "q => p"
    if (q%n /= 4 .or. q%v(4) /= 4) error stop "q values"
    q => null()
    if (associated(q)) error stop "q after null()"

    ! A pointer to a section of an array of PDT objects
    sec => arr(2:6:2)
    if (size(sec) /= 3 .or. sec(1)%n /= 4) error stop "sec"
    if (any(sec(3)%v /= 6)) error stop "sec(3)"
    sec(2)%v(1) = -4
    if (arr(4)%v(1) /= -4) error stop "sec does not alias arr"

    ! Bounds remapping
    grid(1:2, 1:3) => arr
    if (any(shape(grid) /= [2, 3]) .or. grid(1, 1)%n /= 4) error stop "grid shape"
    if (grid(2, 1)%v(2) /= 2 .or. grid(1, 3)%v(3) /= 5) error stop "grid values"

    nullify(p, sec, grid)
    if (associated(p) .or. associated(sec) .or. associated(grid)) error stop "nullify"

    ! A pointer allocated with a runtime length
    allocate(item(rt(2)) :: p)
    if (p%n /= 2) error stop "allocated p"
    p%v = 3
    if (total(p) /= 6) error stop "total(p)"
    deallocate(p)
    print *, "ok"
end program
