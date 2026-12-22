! An element of an array of an extended type passed to a polymorphic
! assumed-size dummy argument is standard sequence association, enabled by
! --std=f23 (#20718), but it is not supported yet: report it rather than
! reinterpreting the elements.
module sequence_element_class_f23_01_mod
    implicit none
    type :: p
        integer :: i = 0
    end type p
    type, extends(p) :: c
        integer :: j = 0
    end type c
contains
    subroutine s(a)
        class(p), intent(inout) :: a(*)
        a(1)%i = 5
    end subroutine s
end module sequence_element_class_f23_01_mod

program sequence_element_class_f23_01
    use sequence_element_class_f23_01_mod
    implicit none
    type(c) :: x(4)
    call s(x(2))
    print *, x%i
end program sequence_element_class_f23_01
