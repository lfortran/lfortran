! DIMENSION on an untyped entity under IMPLICIT NONE must produce a semantic
! error rather than crashing or being silently accepted (#19858).
subroutine dim_untyped_used()
    implicit none
    dimension a(3)
    a(1) = 1.0
end subroutine

subroutine dim_untyped_unused()
    implicit none
    dimension a(3)
end subroutine

subroutine dim_untyped_dummy(x)
    implicit none
    dimension x(3)
end subroutine

subroutine dim_untyped_host()
    implicit none
contains
    subroutine inner()
        dimension y(2)
    end subroutine
end subroutine

program dim_untyped_prog
    implicit none
    dimension b(2)
end program
