program continue_compilation_walrus
    implicit none
    integer :: x
    x := 5
    y := 5
    y := 10
end program

subroutine check_char_array(a)
    implicit none
    character(*), intent(in) :: a(2)
    b := a
end subroutine
