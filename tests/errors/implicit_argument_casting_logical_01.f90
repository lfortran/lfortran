! With --implicit-arg-casting a numeric actual may be passed to a logical dummy
! of an external procedure, but only its address is passed. A procedure that
! requires an explicit interface keeps the error.
subroutine shape_of(flag)
    logical :: flag(:)
    print *, size(flag)
end subroutine

subroutine maybe(flag, n)
    logical :: flag(3)
    integer, optional :: n
    print *, present(n), flag
end subroutine

subroutine text(flag, c)
    logical :: flag(3)
    character(*) :: c
    print *, len(c), flag
end subroutine

program implicit_argument_casting_logical_01
    real(8) :: x(3) = 0
    call shape_of(x)
    call maybe(x)
    call text(x, 7)
end program
