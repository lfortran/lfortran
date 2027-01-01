program monolithic_static_lib_01
    implicit none
    interface
        subroutine msl01_run(delta, res)
            integer, intent(in) :: delta
            integer, intent(out) :: res
        end subroutine msl01_run
    end interface
    integer :: r
    call msl01_run(5, r)
    if (r /= 15) error stop 1
    call msl01_run(7, r)
    if (r /= 22) error stop 2
    print *, r
end program monolithic_static_lib_01
