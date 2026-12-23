! A procedure of the user named GETLOG takes precedence over the GNU
! extension intrinsic.
module getlog_02_mod
    implicit none
contains
    subroutine use_external(name)
        character(*), intent(out) :: name
        external :: getlog
        call getlog(name)
    end subroutine

    subroutine use_internal(n)
        integer, intent(out) :: n
        call getlog(n)
    contains
        subroutine getlog(i)
            integer, intent(out) :: i
            i = 42
        end subroutine
    end subroutine
end module

subroutine getlog(name)
    implicit none
    character(*), intent(out) :: name
    name = 'external getlog'
end subroutine

program getlog_02
    use getlog_02_mod
    implicit none
    character(20) :: name
    integer :: n

    call use_external(name)
    if (name /= 'external getlog') error stop 1
    call use_internal(n)
    if (n /= 42) error stop 2
end program
