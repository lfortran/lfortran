! An element of a character(1) array as the actual argument of an array dummy
! of a bind(c) procedure: the procedure gets the address of the characters that
! start at the element (#15536).
module legacy_array_sections_44_mod
    use, intrinsic :: iso_c_binding, only: c_char, c_int
    implicit none
contains
    integer(c_int) function put_letters(n, text) bind(c)
        integer(c_int), value :: n
        character(kind=c_char), intent(inout) :: text(*)
        integer :: i
        do i = 1, n
            text(i) = achar(iachar("a") + i - 1)
        end do
        put_letters = n
    end function

    integer(c_int) function count_letters(n, text) bind(c)
        integer(c_int), value :: n
        character(kind=c_char), intent(in) :: text(n)
        integer :: i
        count_letters = 0
        do i = 1, n
            if (text(i) >= "a" .and. text(i) <= "z") count_letters = count_letters + 1
        end do
    end function

    subroutine put_in_dummy(table, column)
        character, intent(inout) :: table(5, *)
        integer, intent(in) :: column
        if (put_letters(2, table(4, column)) /= 2) error stop 1
    end subroutine

    subroutine local_actual()
        character(kind=c_char) :: line(5)
        line = "."
        if (put_letters(2, line(3)) /= 2) error stop 11
        if (any(line /= [".", ".", "a", "b", "."])) error stop 12
        if (count_letters(3, line(2)) /= 2) error stop 13
    end subroutine
end module

program legacy_array_sections_44
    use legacy_array_sections_44_mod
    implicit none
    character :: line(6), table(5, 3)
    character, allocatable :: heap(:)
    integer :: j

    j = 2
    line = "."
    if (put_letters(3, line(j)) /= 3) error stop 2
    if (any(line /= [".", "a", "b", "c", ".", "."])) error stop 3
    if (count_letters(4, line(j + 1)) /= 2) error stop 4

    table = "."
    if (put_letters(4, table(1, j)) /= 4) error stop 5
    if (any(table(:, 1) /= ".") .or. any(table(:, 3) /= ".")) error stop 6
    if (any(table(:, 2) /= ["a", "b", "c", "d", "."])) error stop 7
    call put_in_dummy(table, 3)
    if (any(table(:, 3) /= [".", ".", ".", "a", "b"])) error stop 8

    allocate(heap(4))
    heap = "."
    if (put_letters(2, heap(j + 1)) /= 2) error stop 9
    if (any(heap /= [".", ".", "a", "b"])) error stop 10
    call local_actual()
    print *, line, table, heap
end program
