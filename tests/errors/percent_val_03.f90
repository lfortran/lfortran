! The ordinary arguments of a call with `%VAL(arg)` are treated as in the same
! call without it. A procedure that is declared EXTERNAL has an implicit
! interface, so these arguments are not checked against its definition in this
! file. Those of a procedure that is not declared are checked.
subroutine declared_external(p)
    integer(8) :: p
    integer :: i(3), n
    integer, external :: external_function
    external :: external_subroutine
    n = external_function(%val(p), 1.0)  ! Ok
    n = external_function(%val(p), i)  ! Ok
    n = external_function(%val(p), 'ab')  ! Ok
    call external_subroutine(%val(p), 1.0)  ! Ok
    call external_subroutine(%val(p), i)  ! Ok
    call external_subroutine(%val(p), 'ab')  ! Ok
    n = external_function(%val(p))  ! {Error}, the number
    call external_subroutine(%val(p))  ! {Error}, the number
    call external_subroutine(%val(1.0), 1)  ! {Error}, a real address
end subroutine

subroutine not_declared(p)
    integer(8) :: p
    integer :: i(3), n
    n = implicit_function(%val(p), 1.0)  ! {Error}, the type of the second one
    n = implicit_function(%val(p), i)  ! {Error}, an array
    call external_subroutine_2(%val(p), 1.0)  ! {Error}, the type of the second one
    call external_subroutine_2(%val(p), i)  ! {Error}, an array
    n = count_up(%val(p), 1)  ! {Error}, a constant for an intent(inout) argument
    call set_last(%val(p), (n))  ! {Error}, an expression for an intent(out) argument
end subroutine

! The hidden length of an ordinary character argument is passed even if the
! dummy argument has another type.
subroutine character_for_integer(p)
    integer(8) :: p
    external :: integer_between
    call integer_between(%val(p), 1, 'xyz', %val(3_8))  ! Ok
    call integer_between(%val(p), 'ab', 'xyz', %val(3_8))  ! {Error}, 'b' would get the length of 'ab'
end subroutine

integer function external_function(a, n)
    integer :: a(*), n
    external_function = a(n)
end function

integer function implicit_function(a, n)
    integer :: a(*), n
    implicit_function = a(n)
end function

subroutine external_subroutine(a, n)
    integer :: a(*), n
    print *, a(1:n)
end subroutine

subroutine external_subroutine_2(a, n)
    integer :: a(*), n
    print *, a(1:n)
end subroutine

subroutine integer_between(a, n, b)
    character(len=*) :: a, b
    integer :: n
    print *, a, n, b
end subroutine

integer function count_up(a, n)
    integer :: a(*)
    integer, intent(inout) :: n
    n = n + 1
    count_up = a(n)
end function

subroutine set_last(a, n)
    integer :: a(*)
    integer, intent(out) :: n
    n = a(1)
end subroutine
