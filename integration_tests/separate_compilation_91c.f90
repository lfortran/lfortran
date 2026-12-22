! Its modfile refers to the getter of `n` in the modfile of
! separate_compilation_91_b
module separate_compilation_91_c
use separate_compilation_91_b
implicit none
contains
    subroutine scale_twice(x)
    real, intent(inout) :: x(:)
    call scale(x)
    call scale(x)
    end subroutine
end module
