module associate_pointer_assign_01_mod
    implicit none
    type :: box
        integer, pointer :: p => null()
        integer, pointer :: arr_p(:) => null()
    end type
    type :: outer_box
        type(box), pointer :: q => null()
    end type
contains
    function make_box() result(r)
        type(box) :: r
    end function

    subroutine test_associate_pointer_contexts(b_in, b_inout, o_in)
        type(box), intent(in) :: b_in
        type(box), intent(inout) :: b_inout
        type(outer_box), intent(in) :: o_in
        integer, target :: t
        integer, target :: arr_t(2)
        integer, pointer :: ptr

        ! Associate name itself never has the POINTER attribute (F2018 11.1.3.3).
        associate (a => ptr)
            a => t
            nullify(a)
        end associate

        ! Pointer component of an expression-selector associate name.
        associate (a => make_box())
            a%p => t
            a%arr_p(1:2) => arr_t
            nullify(a%p)
        end associate

        ! Pointer component of a nondefinable (INTENT(IN)) associate name.
        associate (a => b_in)
            a%p => t
            nullify(a%p)
        end associate

        ! Definable selector: pointer component association and nullify are valid.
        associate (a => b_inout)
            a%p => t
            a%arr_p(1:2) => arr_t
            nullify(a%p)
        end associate

        ! Traversing a pointer component: modifying q's target does not define a.
        associate (a => o_in)
            a%q%p => t
            nullify(a%q%p)
        end associate
    end subroutine
end module
