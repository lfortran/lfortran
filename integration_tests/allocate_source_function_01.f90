! The source or mold of an ALLOCATE statement references a function that
! returns another value each time: the length and the value of the allocated
! object come from the same reference. See allocate_source_function_02 for
! functions in subscripts and substring bounds of the value.

module allocate_source_function_01_mod
    implicit none
    integer :: calls = 0
contains
    integer function next()
        calls = calls + 1
        next = calls + 1
    end function

    function word() result(w)
        character(:), allocatable :: w
        calls = calls + 1
        w = repeat("w", calls + 1)
    end function

    function name() result(p)
        character(:), pointer :: p
        character(8), target, save :: names = "abcdefgh"
        calls = calls + 1
        p => names(1:calls + 1)
    end function

    function copies(s, n) result(r)
        character(*), intent(in) :: s
        integer, intent(in) :: n
        character(len(s)*n) :: r
        r = repeat(s, n)
    end function
end module

program allocate_source_function_01
    use allocate_source_function_01_mod
    implicit none
    character(8) :: letters = "abcdefgh"

    call expressions()
    call results()
    call molds()
    print *, "ok"

contains

    subroutine check(object, expected)
        character(*), intent(in) :: object, expected
        if (len(object) /= len(expected)) error stop
        if (object /= expected) error stop
    end subroutine

    subroutine expressions()
        character(:), allocatable :: r, q
        integer, allocatable :: i, j
        calls = 0
        allocate(r, source=letters(1:next()) // "x")
        call check(r, "abx")
        deallocate(r)
        calls = 0
        allocate(r, source=trim(letters(1:next())))
        call check(r, "ab")
        deallocate(r)
        calls = 0
        allocate(r, q, source=repeat("ab", next()))
        call check(r, "abab")
        call check(q, "abab")
        calls = 0
        allocate(i, j, source=next() + 1)
        if (i /= 3) error stop
        if (j /= 3) error stop
        if (calls /= 1) error stop
    end subroutine

    subroutine results()
        character(:), allocatable :: r, q
        integer :: n
        calls = 0
        allocate(r, q, source=word())
        call check(r, "ww")
        call check(q, "ww")
        if (calls /= 1) error stop
        deallocate(r, q)
        calls = 0
        allocate(r, q, source=name())
        call check(r, "ab")
        call check(q, "ab")
        if (calls /= 1) error stop
        deallocate(r, q)
        ! the length of the result depends on a variable (#21495)
        n = 2
        allocate(r, source=copies("ab", n))
        call check(r, "abab")
        n = 4
        allocate(q, source=copies("ab", n))
        call check(q, "abababab")
    end subroutine

    subroutine molds()
        character(:), allocatable :: r, q
        calls = 0
        allocate(r, q, mold=letters(1:next()))
        if (len(r) /= 2) error stop
        if (len(q) /= 2) error stop
        deallocate(r)
        calls = 0
        allocate(r, mold=letters(1:next()) // "x")
        if (len(r) /= 3) error stop
        deallocate(r)
        calls = 0
        allocate(r, mold=word())
        if (len(r) /= 2) error stop
    end subroutine
end program
