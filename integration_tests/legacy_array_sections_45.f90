program legacy_array_sections_45
    implicit none
    integer, parameter :: name_limit = 8
    character(name_limit) :: arr(-2:3)
    character(name_limit) :: grid(2, 2)

    arr = 'abc'
    call set_bl_names(name_limit, arr)
    if (trim(arr(1)) /= 'abcw') error stop 1
    if (trim(arr(2)) /= 'abcw') error stop 2
    if (trim(arr(3)) /= 'abc') error stop 3
    if (trim(arr(0)) /= 'abc') error stop 4

    grid(1, 1) = 'a'
    grid(2, 1) = 'b'
    grid(1, 2) = 'c'
    grid(2, 2) = 'd'
    call tag_flat(4, name_limit, grid(1:2, 1:2), 'x')
    if (trim(grid(1, 1)) /= 'ax') error stop 5
    if (trim(grid(2, 1)) /= 'bx') error stop 6
    if (trim(grid(1, 2)) /= 'cx') error stop 7
    if (trim(grid(2, 2)) /= 'dx') error stop 8

    print *, 'ok'
contains
    subroutine set_bl_names(name_limit, names_out)
        integer, intent(in) :: name_limit
        character(name_limit), intent(inout) :: names_out(-2:3)
        call append_tag(1, 2, name_limit, names_out(1), 'w')
    end subroutine set_bl_names

    subroutine append_tag(i1, i2, name_limit, names, tag)
        integer, intent(in) :: i1, i2
        integer, intent(in) :: name_limit
        character(name_limit), intent(inout) :: names(i2)
        character(1), intent(in) :: tag
        integer :: i, l
        do i = i1, i2
            l = min(len_trim(names(i)) + 1, name_limit)
            names(i)(l:l) = tag
        end do
    end subroutine append_tag

    subroutine tag_flat(n, nlen, flat, tag)
        integer, intent(in) :: n, nlen
        character(nlen), intent(inout) :: flat(n)
        character(1), intent(in) :: tag
        integer :: i, l
        do i = 1, n
            l = min(len_trim(flat(i)) + 1, nlen)
            flat(i)(l:l) = tag
        end do
    end subroutine tag_flat
end program legacy_array_sections_45
