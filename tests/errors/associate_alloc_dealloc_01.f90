module associate_alloc_dealloc_01_mod
    implicit none
    type :: box
        integer, allocatable :: a
        integer, allocatable :: arr_a(:)
        integer, pointer :: p => null()
        integer, pointer :: arr_p(:) => null()
    end type
    type :: outer_box
        type(box), pointer :: bp => null()
    end type
contains
    function make_box() result(r)
        type(box) :: r
    end function

    subroutine test_associate_alloc_dealloc(b_in, b_inout, o_in, x_in, x_inout, s_in, s_inout)
        type(box), intent(in) :: b_in
        type(box), intent(inout) :: b_inout
        type(outer_box), intent(in) :: o_in
        integer, intent(in) :: x_in
        integer, intent(inout) :: x_inout
        character(len=80), intent(in) :: s_in
        character(len=80), intent(inout) :: s_inout
        integer, allocatable :: y

        ! Nondefinable (INTENT(IN)) selectors in ALLOCATE/DEALLOCATE contexts.
        associate (ab => b_in, ax => x_in, as => s_in)
            allocate(y, stat=ax)
            allocate(y, errmsg=as)
            allocate(ab%a)
            allocate(ab%arr_a(3))
            allocate(ab%p)
            allocate(ab%arr_p(3))
            deallocate(y, stat=ax)
            deallocate(y, errmsg=as)
            deallocate(ab%a)
            deallocate(ab%arr_a)
            deallocate(ab%p)
            deallocate(ab%arr_p)
        end associate

        ! Expression selectors in ALLOCATE/DEALLOCATE contexts.
        associate (e => x_inout + 1, ab => make_box())
            allocate(y, stat=e)
            deallocate(y, stat=e)
            allocate(ab%a)
            allocate(ab%p)
            deallocate(ab%a)
            deallocate(ab%p)
        end associate

        ! Definable selectors: valid.
        associate (ab => b_inout, ax => x_inout, as => s_inout)
            allocate(ab%a, stat=ax, errmsg=as)
            allocate(ab%p)
            deallocate(ab%a, stat=ax, errmsg=as)
            deallocate(ab%p)
        end associate

        ! Traversing a pointer component: modifying bp's target does not define ao.
        associate (ao => o_in)
            allocate(ao%bp%a)
            allocate(ao%bp%p)
            deallocate(ao%bp%a)
            deallocate(ao%bp%p)
        end associate
    end subroutine
end module
