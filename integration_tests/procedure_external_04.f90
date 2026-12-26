! A procedure declaration statement for a name that has the POINTER attribute
! declares a procedure pointer, also if a type declaration statement or a
! POINTER statement gives the attribute (#21645).
program procedure_external_04
call type_pointer_first
call type_first
call statement_first
call statement_second
call typed_after
call typed_before
call interface_after
call interface_before
print *, "ok"
end program

subroutine type_pointer_first
real, pointer :: f
procedure() :: f
real, external :: twice, four_times
real :: r
f => twice
if (f(3.) /= 6) error stop 11
if (.not. associated(f, twice)) error stop 12
f => four_times
r = f(3.)
if (r /= 12) error stop 13
nullify(f)
if (associated(f)) error stop 14
end subroutine

subroutine type_first
real :: f
procedure() :: f
pointer :: f
real, external :: twice, four_times
real :: r
f => twice
if (f(3.) /= 6) error stop 21
if (.not. associated(f, twice)) error stop 22
f => four_times
r = f(3.)
if (r /= 12) error stop 23
nullify(f)
if (associated(f)) error stop 24
end subroutine

subroutine statement_first
pointer :: f
real :: f
procedure() :: f
real, external :: twice, four_times
real :: r
f => twice
if (f(3.) /= 6) error stop 31
if (.not. associated(f, twice)) error stop 32
f => four_times
r = f(3.)
if (r /= 12) error stop 33
nullify(f)
if (associated(f)) error stop 34
end subroutine

subroutine statement_second
real :: f
pointer :: f
procedure() :: f
real, external :: twice, four_times
real :: r
f => twice
if (f(3.) /= 6) error stop 41
if (.not. associated(f, twice)) error stop 42
f => four_times
r = f(3.)
if (r /= 12) error stop 43
nullify(f)
if (associated(f)) error stop 44
end subroutine

subroutine typed_after
pointer :: f
procedure(real) :: f
real, external :: twice, four_times
real :: r
f => twice
if (f(3.) /= 6) error stop 51
if (.not. associated(f, twice)) error stop 52
f => four_times
r = f(3.)
if (r /= 12) error stop 53
nullify(f)
if (associated(f)) error stop 54
end subroutine

subroutine typed_before
procedure(real) :: f
pointer :: f
real, external :: twice, four_times
real :: r
f => twice
if (f(3.) /= 6) error stop 61
if (.not. associated(f, twice)) error stop 62
f => four_times
r = f(3.)
if (r /= 12) error stop 63
nullify(f)
if (associated(f)) error stop 64
end subroutine

subroutine interface_after
abstract interface
    real function iface(x)
    real, intent(in) :: x
    end function
end interface
pointer :: f
procedure(iface) :: f
real, external :: twice, four_times
real :: r
f => twice
if (f(3.) /= 6) error stop 71
if (.not. associated(f, twice)) error stop 72
f => four_times
r = f(3.)
if (r /= 12) error stop 73
nullify(f)
if (associated(f)) error stop 74
end subroutine

subroutine interface_before
abstract interface
    real function iface(x)
    real, intent(in) :: x
    end function
end interface
procedure(iface) :: f
pointer :: f
real, external :: twice, four_times
real :: r
f => twice
if (f(3.) /= 6) error stop 81
if (.not. associated(f, twice)) error stop 82
f => four_times
r = f(3.)
if (r /= 12) error stop 83
nullify(f)
if (associated(f)) error stop 84
end subroutine

real function twice(x)
real, intent(in) :: x
twice = 2*x
end function

real function four_times(x)
real, intent(in) :: x
four_times = 4*x
end function
