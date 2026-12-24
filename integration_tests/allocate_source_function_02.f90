! A function in a subscript or a substring bound of the source or mold of an
! ALLOCATE statement is referenced once, so the length, the shape and the value
! agree. GFortran references some of these functions again for the value and
! writes past the end of the object if the length is larger then.

module allocate_source_function_02_mod
    implicit none
    integer :: calls = 0
    type :: box
        character(:), allocatable :: text
        character(:), allocatable :: list(:)
        integer, allocatable :: numbers(:)
    end type
contains
    integer function next()
        calls = calls + 1
        next = calls + 1
    end function

    subroutine check_calls(expected)
        integer, intent(in) :: expected
        if (calls /= expected) error stop
        calls = 0
    end subroutine
end module

program allocate_source_function_02
    use allocate_source_function_02_mod
    implicit none
    character(8) :: letters = "abcdefgh"
    character(8) :: rows(3) = ["abcdefgh", "ijklmnop", "qrstuvwx"]
    integer :: numbers(5) = [10, 20, 30, 40, 50]
    character(:), allocatable :: r, q, a(:), b(:)
    integer, allocatable :: i(:), j(:)
    integer :: k

    allocate(r, q, source=letters(1:next()))
    call check_calls(1)
    deallocate(r, q)
    allocate(r, source=letters(next():))
    call check_calls(1)
    if (r /= "bcdefgh") error stop
    deallocate(r)
    allocate(r, source=letters(next():next() + 1))
    call check_calls(2)
    if (r /= "bcd") error stop
    deallocate(r)
    allocate(r, source=letters(1:next()) // rows(next())(1:2))
    call check_calls(2)
    if (r /= "abqr") error stop
    deallocate(r)
    allocate(a, b, source=rows(:)(1:next()))
    call check_calls(1)
    deallocate(a, b)
    allocate(a, mold=rows(1:next())(1:next()))
    call check_calls(2)
    if (size(a) /= 2) error stop
    if (len(a) /= 3) error stop
    allocate(i, j, source=numbers(1:next()))
    call check_calls(1)
    ! the statement is executed several times
    do k = 1, 3
        allocate(r, source=letters(1:next()))
        if (len(r) /= k + 1) error stop
        if (r /= letters(1:k + 1)) error stop
        deallocate(r)
    end do
    call check_calls(3)
    call scalars()
    call character_arrays()
    call integer_arrays()
    call array_molds()
    call components()
    print *, "ok"

contains

    subroutine check(object, expected)
        character(*), intent(in) :: object, expected
        if (len(object) /= len(expected)) error stop
        if (object /= expected) error stop
    end subroutine

    subroutine scalars()
        character(:), allocatable :: r, q
        integer :: stat
        calls = 0
        allocate(r, source=letters(1:next()))
        call check(r, "ab")
        deallocate(r)
        calls = 0
        allocate(r, source=rows(2)(1:next()), stat=stat)
        if (stat /= 0) error stop
        call check(r, "ij")
        deallocate(r)
        calls = 0
        allocate(r, source=letters(1:numbers(next())/10))
        call check(r, "ab")
        deallocate(r)
        ! several objects have the same value
        calls = 0
        allocate(r, q, source=letters(1:next()))
        call check(r, "ab")
        call check(q, "ab")
    end subroutine

    subroutine character_arrays()
        character(:), allocatable :: a(:), b(:)
        calls = 0
        allocate(a, source=rows(:)(1:next()))
        if (size(a) /= 3) error stop
        if (len(a) /= 2) error stop
        if (any(a /= ["ab", "ij", "qr"])) error stop
        if (calls /= 1) error stop
        deallocate(a)
        calls = 0
        allocate(a, b, source=rows(2:3)(1:next()))
        if (size(a) /= 2) error stop
        if (len(a) /= 2) error stop
        if (len(b) /= 2) error stop
        if (any(a /= ["ij", "qr"])) error stop
        if (any(b /= ["ij", "qr"])) error stop
        deallocate(a, b)
        calls = 0
        allocate(a, source=rows(1:next()))
        if (size(a) /= 2) error stop
        if (len(a) /= 8) error stop
        if (any(a /= rows(1:2))) error stop
        deallocate(a)
        calls = 0
        allocate(a(3), source=rows(:)(1:next()))
        if (len(a) /= 2) error stop
        if (any(a /= ["ab", "ij", "qr"])) error stop
        deallocate(a)
        ! a scalar source for an array
        calls = 0
        allocate(a(2), source=letters(1:next()))
        if (len(a) /= 2) error stop
        if (any(a /= "ab")) error stop
    end subroutine

    subroutine integer_arrays()
        integer, allocatable :: i(:), j(:)
        calls = 0
        allocate(i, source=numbers(1:next()))
        if (size(i) /= 2) error stop
        if (any(i /= [10, 20])) error stop
        deallocate(i)
        calls = 0
        allocate(i, j, source=numbers(1:next()))
        if (size(j) /= 2) error stop
        if (any(i /= [10, 20])) error stop
        if (any(j /= [10, 20])) error stop
    end subroutine

    subroutine array_molds()
        character(:), allocatable :: a(:)
        integer, allocatable :: i(:)
        calls = 0
        allocate(a, mold=rows(:)(1:next()))
        if (len(a) /= 2) error stop
        if (size(a) /= 3) error stop
        calls = 0
        allocate(i, mold=numbers(1:next()))
        if (size(i) /= 2) error stop
    end subroutine

    subroutine components()
        type(box) :: b, c
        calls = 0
        allocate(b%text, c%text, source=letters(1:next()))
        call check(b%text, "ab")
        call check(c%text, "ab")
        calls = 0
        allocate(b%list, source=rows(:)(1:next()))
        if (len(b%list) /= 2) error stop
        if (any(b%list /= ["ab", "ij", "qr"])) error stop
        calls = 0
        allocate(b%numbers, source=numbers(1:next()))
        if (size(b%numbers) /= 2) error stop
        if (any(b%numbers /= [10, 20])) error stop
    end subroutine
end program
