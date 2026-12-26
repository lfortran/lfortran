! An unlimited polymorphic object is allocated with a character source whose
! length is known only at run time.
module allocate_source_unlimited_string_01_mod
    implicit none
    type :: box
        class(*), allocatable :: item
    end type
contains
    function copies(s, n) result(r)
        character(*), intent(in) :: s
        integer, intent(in) :: n
        character(len(s)*n) :: r
        r = repeat(s, n)
    end function

    function word(n) result(r)
        integer, intent(in) :: n
        character(:), allocatable :: r
        r = "words"
        r = r(1:n)
    end function

    subroutine check(x, expected)
        class(*), intent(in) :: x
        character(*), intent(in) :: expected
        select type (x)
        type is (character(*))
            if (len(x) /= len(expected)) error stop
            if (x /= expected) error stop
        class default
            error stop
        end select
    end subroutine
end module

program allocate_source_unlimited_string_01
    use allocate_source_unlimited_string_01_mod
    implicit none
    class(*), allocatable :: a, b
    class(*), pointer :: p
    type(box) :: x(2)
    character(:), allocatable :: s
    character(:), pointer :: q
    character(5), target :: t = "fghij"
    integer :: n

    s = "abc"
    allocate(a, b, source=s)
    call check(a, "abc")
    call check(b, "abc")
    ! The object is a copy
    s = "xyz"
    call check(a, "abc")
    deallocate(a, b)

    n = 2
    allocate(a, source=copies("ab", n))
    call check(a, "abab")
    deallocate(a)
    n = 3
    allocate(a, source=copies("ab", n))
    call check(a, "ababab")
    deallocate(a)
    allocate(a, source=repeat("xy", n))
    call check(a, "xyxyxy")
    allocate(b, source=word(n + 1) // "x")
    call check(b, "wordx")
    deallocate(b)
    allocate(b, source=word(n))
    call check(b, "wor")

    q => t(2:4)
    allocate(p, source=q)
    call check(p, "ghi")
    deallocate(p)
    allocate(x(n - 1)%item, source=trim("ab  "))
    call check(x(2)%item, "ab")
    print *, "ok"
end program
