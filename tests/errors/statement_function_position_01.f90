! With implicit typing, an assignment to an array whose declaration was
! forgotten is not a statement function definition (#21825, #21837)
subroutine forgotten_array(n)
    integer, intent(in) :: n
    k = n
    w(k) = 3.0
    w(k + 1) = 3.0
    w(:) = 1.0
end subroutine

subroutine late_definition(x)
    x = 1.0
    area(r) = 3.14*r*r
    x = area(x)
end subroutine

subroutine not_first(n)
    dimension list(3)
    list(n) = 1
    next(k) = k + 1
end subroutine
