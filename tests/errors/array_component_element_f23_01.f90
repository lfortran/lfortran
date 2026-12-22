! `w%u(2)` with `w` an array is an array expression strided by the size of an
! element of `w`. --std=f23 enables sequence association of array element
! actual arguments (#20718), but this argument is still rejected, as in the
! default mode, until it is gathered from the elements it names.
program array_component_element_f23_01
    implicit none
    type :: t
        integer :: u(3)
    end type t
    type(t) :: w(2)
    w(1)%u = [1, 2, 3]
    w(2)%u = [4, 5, 6]
    call s(w%u(2))
contains
    subroutine s(a)
        integer, intent(inout) :: a(2)
        a = 0
    end subroutine s
end program array_component_element_f23_01
