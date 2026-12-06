! Procedures whose locals are finalized at their end call a FINAL
! procedure, so a caller must see the side effects of the call.
module finalization_61_m
    implicit none
    integer :: finalizations = 0

    type :: obj_t
        integer :: dummy = 0
    contains
        final :: count_finalizations
    end type

    type :: holder_t
        type(obj_t) :: obj
    end type

    type :: alloc_holder_t
        type(obj_t), allocatable :: obj
    end type

contains

    subroutine count_finalizations(self)
        type(obj_t), intent(inout) :: self
        finalizations = finalizations + 1
        self%dummy = 0
    end subroutine

    subroutine local_obj(n)
        integer, intent(in) :: n
        type(obj_t) :: obj
        obj%dummy = n
    end subroutine

    subroutine local_component(n)
        integer, intent(in) :: n
        type(holder_t) :: h
        h%obj%dummy = n
    end subroutine

    subroutine local_alloc_component(n)
        integer, intent(in) :: n
        type(alloc_holder_t) :: h
        h%obj = obj_t(n)
    end subroutine

    subroutine block_local(n)
        integer, intent(in) :: n
        block
            type(obj_t) :: obj
            obj%dummy = n
        end block
    end subroutine

    integer function local_in_function(n) result(r)
        integer, intent(in) :: n
        type(obj_t) :: obj
        obj%dummy = n
        r = obj%dummy + 1
    end function

end module

program finalization_61
    use finalization_61_m
    implicit none
    integer :: before, r

    before = finalizations
    call local_obj(1)
    if (finalizations - before /= 1) error stop 1

    before = finalizations
    call local_component(2)
    if (finalizations - before /= 1) error stop 2

    before = finalizations
    call local_alloc_component(3)
    if (finalizations - before < 1) error stop 3

    before = finalizations
    call block_local(4)
    if (finalizations - before /= 1) error stop 4

    before = finalizations
    r = local_in_function(5)
    if (r /= 6) error stop 5
    if (finalizations - before /= 1) error stop 6

    print *, "ok"
end program
