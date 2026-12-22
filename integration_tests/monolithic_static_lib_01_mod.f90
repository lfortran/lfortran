module msl01_mod
    implicit none
    integer :: acc = 10
contains
    subroutine bump(delta)
        integer, intent(in) :: delta
        acc = acc + delta
    end subroutine bump

    integer function get_acc() result(r)
        r = acc
    end function get_acc
end module msl01_mod
