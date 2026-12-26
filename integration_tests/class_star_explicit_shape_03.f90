! Passing a character array actual (lowered via StringArraySinglePointer with
! CChar element physical type) to an explicit-shape class(*) dummy must still
! build the shared character vtable, type-info, copy, and allocate helpers
! using DescriptorString layout rather than CChar (i8).
program class_star_explicit_shape_03
    implicit none
    character(len=10), allocatable :: cvals(:)
    class(*), allocatable :: poly, poly2

    allocate(cvals(2))
    cvals(1) = 'hello'
    cvals(2) = 'world'
    call sink(2, cvals)

    ! Exercise the shared character vtable (type-info, allocate, copy, finalize)
    ! after it was first created by the explicit-shape class(*) character call.
    allocate(poly, source='hello_poly')
    poly2 = poly
    select type (poly2)
    type is (character(len=*))
        if (poly2 /= 'hello_poly') error stop 1
    class default
        error stop 2
    end select

    print *, "ok"
contains
    subroutine sink(n, x)
        integer, intent(in) :: n
        class(*), intent(in) :: x(n)
        if (size(x) /= n) error stop 3
    end subroutine
end program
