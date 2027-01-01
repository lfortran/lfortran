! If a function is not declared, and no implicit typing rule gives it a type
! (F2018 8.7), a reference to it is an error, also with --implicit-interface:
! a guessed type would give wrong results.
module implicit_interface_undeclared_function_01_mod
implicit none
contains

subroutine undeclared(x)
real(8), intent(out) :: x
x = f(1.0d0)  ! {Error} `f` is not declared
end subroutine

subroutine undeclared_array(i)
integer, intent(inout) :: i
a(i) = 2  ! {Error} `a` is not declared
i = a(1:2)  ! {Error} `a` is not declared
end subroutine

subroutine undeclared_in_block(i)
integer, intent(inout) :: i
block
i = f(i)  ! {Error} `f` is not declared
end block
end subroutine

subroutine declared(i)
implicit integer(k)
integer, intent(inout) :: i
integer, external :: l
integer :: m
i = k(i) + l(i) + m(i)
end subroutine

end module

subroutine implicitly_typed(i, x)
integer, intent(inout) :: i
real, intent(inout) :: x
i = n(i)
x = p(x)
end subroutine
