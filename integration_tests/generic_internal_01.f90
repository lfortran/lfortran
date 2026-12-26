! An internal procedure hides a generic interface of the same name that its
! host accesses by host association
module generic_internal_01_kinds
    implicit none
    interface oddness
        module procedure oddness_int, oddness_real
    end interface
contains
    integer function oddness_int(k)
        integer, intent(in) :: k
        oddness_int = mod(k, 2)
    end function

    integer function oddness_real(x)
        real, intent(in) :: x
        oddness_real = 10 + mod(int(x), 2)
    end function
end module

module generic_internal_01_mod
    use generic_internal_01_kinds
    implicit none
    interface move
        module procedure move_int
    end interface
contains
    subroutine move_int(k)
        integer, intent(inout) :: k
        k = k + 1
    end subroutine

    ! Other arguments than every specific procedure
    integer function two_arguments(a, b)
        integer, intent(in) :: a, b
        two_arguments = oddness(a, b)
    contains
        integer function oddness(m, n)
            integer, intent(in) :: m, n
            oddness = 100 + m - n
        end function
    end function

    ! The same arguments as one of the specific procedures
    integer function same_arguments(k)
        integer, intent(in) :: k
        integer :: n
        n = k
        call move(n)
        same_arguments = oddness(n) + from_sibling() + applied(oddness)
    contains
        integer function oddness(m)
            integer, intent(in) :: m
            oddness = 1000*m
        end function
        subroutine move(m)
            integer, intent(inout) :: m
            m = m*3
        end subroutine
        integer function from_sibling()
            from_sibling = oddness(1)
        end function
    end function

    integer function applied(f)
        interface
            integer function f(m)
                integer, intent(in) :: m
            end function
        end interface
        applied = f(2)
    end function

    ! The generic is still there for the other procedures
    integer function hidden_nowhere(k)
        integer, intent(in) :: k
        integer :: n
        n = k
        call move(n)
        hidden_nowhere = oddness(n) + oddness(3.0)
    end function
end module

program generic_internal_01
    use generic_internal_01_mod, only: two_arguments, same_arguments, &
        hidden_nowhere
    implicit none
    if (two_arguments(5, 3) /= 102) error stop 1
    if (same_arguments(2) /= 9000) error stop 2
    if (hidden_nowhere(4) /= 12) error stop 3
    print *, "ok"
end program
