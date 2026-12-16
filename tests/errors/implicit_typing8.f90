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

integer function dim_untyped_function_dummy(x)
    implicit none
    dimension x(3)
    dim_untyped_function_dummy = 1
end function

! The function result gets its type from the prefix; only `q` is untyped.
integer function dim_typed_result()
    implicit none
    dimension dim_typed_result(2), q(3)
    dim_typed_result = 1
end function
