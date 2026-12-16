! An assumed-type (type(*)) variable shall not have a subobject reference
! (F2018 C709 / C710, #20478).
module assumed_type_subobject_01
    use iso_c_binding, only: c_ptr, c_loc
    implicit none
contains
    subroutine bad_element(buf)
        type(*), dimension(*), target, intent(inout) :: buf
        type(c_ptr) :: p
        p = c_loc(buf(1))
    end subroutine

    subroutine bad_section(buf)
        type(*), dimension(:), target, intent(in) :: buf
        type(c_ptr) :: p
        p = c_loc(buf(1:2))
    end subroutine

    subroutine bad_component(buf)
        type(*), intent(in) :: buf
        print *, buf%x
    end subroutine

    subroutine bad_tbp(buf)
        type(*), intent(in) :: buf
        call buf%foo()
    end subroutine

    subroutine bad_select_rank(buf)
        type(*), dimension(..), target, intent(in) :: buf
        type(c_ptr) :: p
        select rank (buf)
        rank (1)
            p = c_loc(buf(1))
        end select
    end subroutine

    subroutine ok_whole(buf)
        type(*), dimension(*), target, intent(inout) :: buf
        type(c_ptr) :: p
        p = c_loc(buf)
    end subroutine
end module
