program implicit_interface_125
    use implicit_interface_125_wrap, only: y
    implicit none
    integer :: a, r
    logical :: b
    integer, external :: implicit_interface_125_fn

    call implicit_interface_125_sub(a, b)
    if (a /= 42 .or. .not. b .or. y /= 2) error stop

    call test_explicit_external()

    r = implicit_interface_125_fn(10)
    if (r /= 17) error stop

    print *, a, b, r, y
contains
    subroutine test_explicit_external()
        integer :: a2
        logical :: b2
        external :: implicit_interface_125_sub
        call implicit_interface_125_sub(a2, b2)
        if (a2 /= 42 .or. .not. b2) error stop
    end subroutine test_explicit_external
end program implicit_interface_125
