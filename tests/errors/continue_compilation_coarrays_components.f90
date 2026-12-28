program continue_compilation_coarrays_components
    implicit none
    type :: ta
        integer, allocatable :: a(:)
    end type
    type :: tp
        integer, pointer :: p => null()
    end type
    type :: tn
        type(ta) :: inner
    end type
    type, extends(ta) :: tchild
        integer :: k
    end type
    ! an allocatable component
    type(ta), save :: x[*]
    ! an allocatable coarray of a type with an allocatable component
    type(ta), allocatable :: y[:]
    ! a pointer component
    type(tp), save :: p[*]
    ! the allocatable component is in a component
    type(tn), save :: n[*]
    ! the allocatable component is in the parent type
    type(tchild), save :: ch[*]
    ! not a coarray, so no error
    type(ta) :: plain
end program
