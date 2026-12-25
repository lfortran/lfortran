! The name of an external procedure of the same file is a local entity of a
! program unit only if it is implicitly typed there and the unit does not
! reference the procedure
integer function func(k)
    integer :: k
    func = k
end function

subroutine sub
end subroutine

subroutine s1
    implicit none
    assign 10 to func  ! {Error} Variable 'func' is not declared
10  continue
end subroutine

subroutine s2
    implicit none
    integer :: j
    func(j) = j + 1  ! {Error} The LHS of assignment can only be a variable or an array reference
end subroutine

subroutine s3
    call sub
    assign 10 to sub  ! {Error} Assign target needs to be a variable
10  continue
end subroutine

subroutine s4
    external func
    assign 10 to func  ! {Error} Assign target needs to be a variable
10  continue
end subroutine

subroutine s5
    k = 1
    func(j) = j + 1  ! {Error} The LHS of assignment can only be a variable or an array reference
end subroutine

subroutine s6
    implicit none
    assign 10 to other  ! {Error} Variable 'other' is not declared
10  continue
end subroutine
