subroutine implicit_interface_125_sub(a, b)
    implicit none
    integer, intent(out) :: a
    logical, intent(out) :: b
    a = 42
    b = .true.
end subroutine implicit_interface_125_sub

integer function implicit_interface_125_fn(n)
    implicit none
    integer, intent(in) :: n
    implicit_interface_125_fn = n + 7
end function implicit_interface_125_fn
