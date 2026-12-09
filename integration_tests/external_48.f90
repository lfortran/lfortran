! Verifies --detect-leaks and linking across TUs for:
! - module struct global with scalar allocatable component
! - module struct global with fixed-length character + scalar allocatable
! - bind(c) module struct global with fixed-size array component
! - procedure SAVE allocatable in a separately compiled non-program TU (#17288)
program external_48
    use external_48_mod, only: cg
    implicit none
    interface
        subroutine external_48_fill(res)
            integer, intent(out) :: res
        end subroutine
    end interface
    integer :: res
    call external_48_fill(res)
    print *, res, sum(cg%a)
    if (res /= 51) error stop 3
    if (sum(cg%a) /= 10) error stop 4
end program external_48
