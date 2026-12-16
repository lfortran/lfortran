module implicit_interface_125_sub
    implicit none
    integer :: x = 1
end module implicit_interface_125_sub

module implicit_interface_125_fn
    implicit none
    integer :: z = 3
end module implicit_interface_125_fn

module implicit_interface_125_wrap
    use implicit_interface_125_sub, only: x
    use implicit_interface_125_fn, only: z
    implicit none
    integer :: y = 2
end module implicit_interface_125_wrap
