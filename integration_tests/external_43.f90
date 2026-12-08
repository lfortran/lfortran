! Global procedures that use module variables and module procedures, in a
! file of their own with those modules, whether or not the main program
! uses the modules itself (#17288, #17795).
program external_43
    use external_43_shared, only: counter, history, tags
    implicit none
    interface
        subroutine type_subroutine(ain, aout)
            integer, intent(in) :: ain
            integer, intent(out) :: aout
        end subroutine type_subroutine
        subroutine no_type_subroutine(ain, aout)
            integer, intent(in) :: ain
            integer, intent(out) :: aout
        end subroutine no_type_subroutine
        subroutine work_sum(s)
            real, intent(out) :: s
        end subroutine work_sum
        subroutine count_twice()
        end subroutine count_twice
    end interface
    integer :: a, b
    real :: s
    if (any(tags%id /= 10) .or. tags(1)%name /= "xyz") error stop
    call no_type_subroutine(5, a)
    call type_subroutine(5, b)
    print *, a, b
    if (a /= 105) error stop
    if (b /= 205) error stop
    call work_sum(s)
    print *, s
    if (abs(s - 21.0) > 1e-6) error stop
    call count_twice()
    print *, counter, history
    if (counter /= 2) error stop
    if (size(history) /= 2) error stop
    if (any(history /= [1, 2])) error stop
end program external_43
