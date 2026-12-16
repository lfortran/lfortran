! Recursive inline (non-pointer/non-allocatable) derived-type component cycles
! violate F2018 C744 and must be rejected, while pointer and allocatable
! recursive components remain valid.
program recursive_derived_type_01
    implicit none

    ! Valid recursive types using pointer / allocatable storage
    type :: valid_node
        integer :: val
        type(valid_node), pointer :: next => null()
        type(valid_node), allocatable :: child
    end type

    type :: mutual_a
        type(mutual_b), pointer :: bp => null()
    end type

    type :: mutual_b
        type(mutual_a), allocatable :: aa
    end type

    ! Invalid: direct inline self-recursion
    type :: self_inline
        type(self_inline) :: x
    end type

    ! Invalid: fixed-size array inline self-recursion
    type :: array_inline
        type(array_inline) :: x(2)
    end type

    ! Invalid: parameterized derived type inline self-recursion
    type :: pdt_inline(k)
        integer, kind :: k
        type(pdt_inline(k)) :: x
    end type

    ! Outer type with same name as inner recursive type below
    type :: shadowed
        integer :: i
    end type

contains

    subroutine inner_shadow()
        ! Invalid: must bind to inner `shadowed`, not the outer `shadowed`
        type :: shadowed
            type(shadowed) :: x
        end type
    end subroutine

end program recursive_derived_type_01
