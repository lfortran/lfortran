program pointer_intent_in_comp_01
    implicit none
    type :: inner_t
        integer :: val = 0
    end type
    type :: outer_t
        type(inner_t) :: doc
    end type
    type(outer_t), target :: s
    integer :: got

    s%doc%val = 123
    call read_ptr(s%doc, got)
    if (got /= 123) error stop 1
    print *, "ok"
contains
    subroutine read_ptr(p, out)
        type(inner_t), pointer, intent(in) :: p
        integer, intent(out) :: out
        out = p%val
    end subroutine
end program
