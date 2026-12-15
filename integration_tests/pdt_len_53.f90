! A function whose result is an allocatable with a deferred length, allocated
! inside the function with a length taken from the argument, serves as a user
! constructor through a generic interface with the same name as the type
! (7.5.10 C7108). The length parameter is named "len". The result is assigned
! to an allocatable whose length changes between assignments (10.2.1.3), and
! x = grow(x) reads x while x is reallocated with a longer length.
module pdt_len_53_m
    implicit none
    type :: vector_type(len)
        integer, len :: len
        integer :: values(len)
    end type
    interface vector_type
        module procedure make_vector
    end interface
contains
    function make_vector(values) result(v)
        integer, intent(in) :: values(:)
        type(vector_type(len=:)), allocatable :: v
        if (allocated(v)) error stop "result allocated on entry"
        allocate(vector_type(len=size(values)) :: v)
        v%values = values
    end function

    function grow(x) result(y)
        type(vector_type(*)), intent(in) :: x
        type(vector_type(:)), allocatable :: y
        allocate(vector_type(x%len + 1) :: y)
        y%values(1:x%len) = x%values
        y%values(x%len + 1) = x%len + 1
    end function

    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function
end module

program pdt_len_53
    use pdt_len_53_m
    implicit none
    type(vector_type(len=:)), allocatable :: vector
    integer :: i

    vector = vector_type([1, 2])
    if (vector%len /= 2) error stop "vector%len /= 2"
    if (any(vector%values /= [1, 2])) error stop "vector%values 1"

    vector = vector_type([1, 2, 3])
    if (vector%len /= 3) error stop "vector%len /= 3"
    if (any(vector%values /= [1, 2, 3])) error stop "vector%values 2"

    vector = vector_type([(i, i = 1, rt(6))])
    if (vector%len /= 6 .or. vector%values(6) /= 6) error stop "vector of runtime length"

    vector = vector_type([integer :: 4])
    if (vector%len /= 1 .or. vector%values(1) /= 4) error stop "vector of length 1"

    ! The right side refers to the variable being reallocated
    vector = grow(vector)
    if (vector%len /= 2 .or. any(vector%values /= [4, 2])) error stop "grow 1"
    vector = grow(grow(vector))
    if (vector%len /= 4 .or. any(vector%values /= [4, 2, 3, 4])) error stop "grow 2"

    ! The length parameter can be inquired about on a function result
    ! through an associate name
    associate (w => vector_type([9, 8, 7, 6, 5]))
        if (w%len /= 5 .or. w%values(5) /= 5) error stop "associate w"
    end associate
    print *, "ok"
end program
