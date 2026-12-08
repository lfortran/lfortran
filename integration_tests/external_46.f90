! Main program calling a module procedure whose array bound uses a module
! variable, where the module is defined alongside a global procedure (#17288).
program external_46
    use external_46_m
    implicit none
    interface
        subroutine external_46_gproc(k)
            integer, intent(out) :: k
        end subroutine
    end interface
    real :: a(3), b(3)
    integer :: k
    a = [1.0, 2.0, 3.0]
    b = scale_arr(a)
    call external_46_gproc(k)
    print *, b, k
    if (abs(b(1) - 2.0) > 1e-6) error stop 1
    if (abs(b(2) - 4.0) > 1e-6) error stop 2
    if (abs(b(3) - 6.0) > 1e-6) error stop 3
    if (k /= 7) error stop 4
end program
