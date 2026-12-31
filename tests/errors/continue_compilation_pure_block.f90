! C1599: a local variable of a BLOCK construct in a pure procedure cannot have
! the SAVE attribute, also not one implied by an initializer
module continue_compilation_pure_block_m
    implicit none
    type :: s_t
        integer :: c(3) = 1
    end type
    integer :: modv = 3
    integer, save :: arr(4) = 2
    type(s_t), save :: s
contains
    pure subroutine explicit_save(x)
        integer, intent(out) :: x
        block
            integer, save :: k  ! {Error} cannot have the save attribute
            k = 1
            x = k
        end block
    end subroutine

    pure subroutine initialized(x)
        integer, intent(out) :: x
        block
            integer :: k = 1  ! {Error} cannot have an initial value
            x = k
        end block
    end subroutine

    pure subroutine null_pointer(x)
        integer, intent(out) :: x
        block
            integer, pointer :: k => null()  ! {Error} cannot have an initial value
            x = 1
            if (associated(k)) x = 2
        end block
    end subroutine

    elemental integer function nested(i) result(r)
        integer, intent(in) :: i
        associate (j => i + 1)
            outer: block
                integer :: ok
                ok = j
                block
                    integer, save :: k  ! {Error} cannot have the save attribute
                    k = ok
                    r = k
                end block
            end block outer
        end associate
    end function

    pure integer function valid(i) result(r)
        integer, intent(in) :: i
        block
            integer, parameter :: one = 1
            integer, pointer :: p
            type :: t
                integer :: k = 2
            end type
            type(t) :: v
            nullify(p)
            r = i + one + v%k
            if (associated(p)) r = 0
        end block
    end function

    ! An associate name is not a saved variable if its selector is one
    pure integer function valid_associate() result(r)
        associate (w => modv, part => arr(2:3), c => s%c, whole => arr)
            associate (v => w)
                block
                    integer :: k
                    k = v + part(1)
                    r = k + c(1) + whole(4)
                end block
            end associate
        end associate
        block
            associate (u => modv)
                r = r + u
            end associate
        end block
    end function

    integer function impure_block() result(r)
        block
            integer :: k = 0
            k = k + 1
            r = k
        end block
    end function
end module
