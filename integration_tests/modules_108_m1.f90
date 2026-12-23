module modules_108_m1
    implicit none
contains
    subroutine helper(x)
        integer, intent(out) :: x
        x = 42
    end subroutine
end module
