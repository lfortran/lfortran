! A binding label in an object file does not replace the external procedure of
! the same Fortran name in a static library.
program monolithic_static_lib_03
    use iso_c_binding, only: c_int
    implicit none
    interface
        subroutine msl03_handler(i)
            integer, intent(out) :: i
        end subroutine msl03_handler
        subroutine msl03_c(i) bind(c, name="msl03_handler_c")
            import :: c_int
            integer(c_int), intent(out) :: i
        end subroutine msl03_c
    end interface
    integer :: i
    integer(c_int) :: j
    call msl03_handler(i)
    if (i /= 1) error stop 1
    call msl03_c(j)
    if (j /= 2) error stop 2
end program monolithic_static_lib_03
