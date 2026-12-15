! Tests that the POINTER attribute is preserved on declarations whose type is a
! deferred type parameter (`type(t), pointer :: ...`), for scalar components,
! array components, and procedure dummy arguments, instantiated with both
! derived and intrinsic types.
module template_deferred_type_pointer_01_m
    implicit none
    private
    public :: item_t, test_deferred_type_pointer

    type :: item_t
        integer :: val = 0
    end type

    template ptr_tmpl {t}
        deferred type :: t
        private
        public :: box_t, array_box_t, redirect

        type :: box_t
            type(t), pointer :: item
        end type

        type :: array_box_t
            type(t), pointer :: items(:)
        end type
    contains
        subroutine redirect(p, x)
            type(t), pointer, intent(inout) :: p
            type(t), target, intent(inout) :: x
            p => x
        end subroutine
    end template

contains

    subroutine test_deferred_type_pointer()
        instantiate ptr_tmpl {item_t}, &
            only: item_box_t => box_t, redirect_item => redirect
        instantiate ptr_tmpl {integer}, &
            only: int_box_t => box_t, int_array_box_t => array_box_t, &
                  redirect_int => redirect

        type(item_t), target :: a, b
        type(item_box_t) :: ibox
        integer, target :: n, m
        integer, target :: arr(3)
        type(int_box_t) :: nbox
        type(int_array_box_t) :: abox

        a%val = 10
        b%val = 20
        nullify(ibox%item)
        if (associated(ibox%item)) error stop 1

        call redirect_item(ibox%item, a)
        if (.not. associated(ibox%item, a)) error stop 2
        if (ibox%item%val /= 10) error stop 3
        ibox%item%val = 15
        if (a%val /= 15) error stop 4

        call redirect_item(ibox%item, b)
        if (.not. associated(ibox%item, b)) error stop 5
        if (ibox%item%val /= 20) error stop 6

        nullify(ibox%item)
        if (associated(ibox%item)) error stop 7

        n = 7
        m = 9
        nullify(nbox%item)
        if (associated(nbox%item)) error stop 8

        call redirect_int(nbox%item, n)
        if (.not. associated(nbox%item, n)) error stop 9
        if (nbox%item /= 7) error stop 10
        nbox%item = 11
        if (n /= 11) error stop 11

        call redirect_int(nbox%item, m)
        if (.not. associated(nbox%item, m)) error stop 12
        if (nbox%item /= 9) error stop 13

        arr = [1, 2, 3]
        abox%items => arr
        if (.not. associated(abox%items, arr)) error stop 14
        if (size(abox%items) /= 3) error stop 15
        abox%items(2) = 42
        if (arr(2) /= 42) error stop 16
    end subroutine

end module

program template_deferred_type_pointer_01
    use template_deferred_type_pointer_01_m
    implicit none

    call test_deferred_type_pointer()
end program
