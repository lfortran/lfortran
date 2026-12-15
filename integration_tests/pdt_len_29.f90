! A len PDT with a default len, a component array sized by the len, a
! generic copy function whose result len is var%dim, and a formatting
! routine taking an assumed-len dummy. Copies of objects with different lens
! are made in either order and passed straight to the assumed-len dummy; an
! ASSOCIATE selector is such a function reference (7.5.3, 15.5.2.5, 11.1.3).
module pdt_len_29_m
    implicit none

    type :: vector(dim)
        integer, len :: dim = 1
        real :: value
        real :: other(dim)
    end type

    interface copy
        module procedure :: copy_vector
    end interface

contains

    function copy_vector(var) result(new_vector)
        type(vector(*)), intent(in) :: var
        type(vector(var%dim)) :: new_vector
        new_vector%value = var%value
        new_vector%other = var%other
    end function

    function show(var) result(str)
        type(vector(*)), intent(in) :: var
        character(len=80) :: str
        write(str, "(i0,':',f4.1,':',*(f4.1))") var%dim, var%value, var%other
    end function

    subroutine init(var)
        type(vector(*)), intent(inout) :: var
        integer :: i
        var%value = 1
        do i = 1, var%dim
            var%other(i) = i
        end do
    end subroutine

end module

program pdt_len_29
    use pdt_len_29_m
    implicit none
    type(vector(4)) :: x
    type(vector(3)) :: y
    type(vector) :: z
    character(len=80) :: sx, sy

    call init(x)
    call init(y)
    call init(z)
    sx = show(x)
    sy = show(y)
    if (sx /= "4: 1.0: 1.0 2.0 3.0 4.0") error stop "show(x)"
    if (sy /= "3: 1.0: 1.0 2.0 3.0") error stop "show(y)"
    if (show(z) /= "1: 1.0: 1.0") error stop "show(z)"

    ! x first, then y
    if (show(copy(x)) /= sx) error stop "copy(x) 1"
    if (show(copy(y)) /= sy) error stop "copy(y) 1"
    ! y first, then x
    if (show(copy(y)) /= sy) error stop "copy(y) 2"
    if (show(copy(x)) /= sx) error stop "copy(x) 2"
    if (show(copy(z)) /= "1: 1.0: 1.0") error stop "copy(z)"
    if (show(copy(copy(y))) /= sy) error stop "copy(copy(y))"

    associate (c => copy(y))
        if (c%dim /= 3) error stop "associate c%dim"
        if (size(c%other) /= 3) error stop "associate size(c%other)"
        if (any(c%other /= [1.0, 2.0, 3.0])) error stop "associate c%other"
    end associate
    associate (c => copy(x), d => copy(y))
        if (c%dim /= 4 .or. d%dim /= 3) error stop "associate c, d"
        if (abs(sum(c%other) - 10) > 1e-6 .or. abs(sum(d%other) - 6) > 1e-6) error stop "associate sums"
    end associate
    print *, "ok"
end program
