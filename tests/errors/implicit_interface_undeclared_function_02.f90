! Without --implicit-typing, a function must be declared in every program unit.
subroutine undeclared(i)
integer, intent(inout) :: i
i = k(i)  ! {Error} `k` is not declared
end subroutine

subroutine undeclared_implicit_none(i)
implicit none
integer, intent(inout) :: i
i = k(i)  ! {Error} `k` is not declared
end subroutine

subroutine declared(i)
integer, intent(inout) :: i
integer, external :: l
integer :: m
i = l(i) + m(i)
end subroutine
