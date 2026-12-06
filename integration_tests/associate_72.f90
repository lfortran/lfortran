program associate_72
    implicit none
    type :: box_t
        class(*), allocatable :: item
    end type
    type(box_t) :: b
    integer :: got

    got = -1
    associate(a => b)
        call sub(a%item, got)
    end associate
    if (got /= 0) error stop 1

    allocate(b%item, source=42)
    associate(a => b)
        call sub(a%item, got)
    end associate
    if (got /= 42) error stop 2
    print *, "ok"
contains
    subroutine sub(x, out)
        class(*), intent(in), optional :: x
        integer, intent(out) :: out
        out = 0
        if (present(x)) then
            select type (x)
            type is (integer)
                out = x
            end select
        end if
    end subroutine
end program
