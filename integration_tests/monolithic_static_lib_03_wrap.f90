subroutine msl03_handler(i) bind(c, name="msl03_handler_c")
    use iso_c_binding, only: c_int
    implicit none
    integer(c_int), intent(out) :: i
    i = 2
end subroutine msl03_handler
