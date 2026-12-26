! `procedure() :: f` and a type declaration of `f`, with POINTER from one of them
! or from a POINTER statement, declare a procedure pointer with an implicit
! interface and a result of that type, in every order (#21645, #15438).
program procedure_external_05
implicit none
call type_then_procedure_real8
call type_then_procedure_int8
call type_then_procedure_log
call type_then_procedure_cmplx8
call type_then_procedure_chars
call type_then_procedure_default_real
call procedure_then_type_real8
call procedure_then_type_int8
call procedure_then_type_log
call procedure_then_type_cmplx8
call procedure_then_type_chars
call procedure_then_type_default_real
call type_then_pointer_real8
call type_then_pointer_chars
call pointer_then_type_real8
call pointer_then_type_chars
call statement_last_real8
call statement_last_chars
call statement_first_real8
call statement_first_chars
print *, "ok"
end program

subroutine type_then_procedure_real8
implicit none
real(8), pointer :: f
procedure() :: f
real(8), external :: quarter
real(8) :: r
f => quarter
if (.not. associated(f, quarter)) error stop 1
r = f(3)
if (r /= 0.75d0) error stop 2
nullify(f)
if (associated(f)) error stop 3
end subroutine

subroutine type_then_procedure_int8
implicit none
integer(8), pointer :: f
procedure() :: f
integer(8), external :: billions
integer(8) :: r
f => billions
if (.not. associated(f, billions)) error stop 4
r = f(3)
if (r /= 3000000000_8) error stop 5
nullify(f)
if (associated(f)) error stop 6
end subroutine

subroutine type_then_procedure_log
implicit none
logical, pointer :: f
procedure() :: f
logical, external :: is_three
logical :: r
f => is_three
if (.not. associated(f, is_three)) error stop 7
r = f(3)
if (r .neqv. .true.) error stop 8
nullify(f)
if (associated(f)) error stop 9
end subroutine

subroutine type_then_procedure_cmplx8
implicit none
complex(8), pointer :: f
procedure() :: f
complex(8), external :: with_one
complex(8) :: r
f => with_one
if (.not. associated(f, with_one)) error stop 10
r = f(3)
if (r /= (3d0, 1d0)) error stop 11
nullify(f)
if (associated(f)) error stop 12
end subroutine

subroutine type_then_procedure_chars
implicit none
character(3), pointer :: f
procedure() :: f
character(3), external :: letters
character(3) :: r
f => letters
if (.not. associated(f, letters)) error stop 13
r = f(3)
if (r /= "ccc") error stop 14
nullify(f)
if (associated(f)) error stop 15
end subroutine

subroutine type_then_procedure_default_real
implicit none
real, pointer :: f
procedure() :: f
real, external :: half
real :: r
f => half
if (.not. associated(f, half)) error stop 16
r = f(3)
if (r /= 1.5) error stop 17
nullify(f)
if (associated(f)) error stop 18
end subroutine

subroutine procedure_then_type_real8
implicit none
procedure() :: f
real(8), pointer :: f
real(8), external :: quarter
real(8) :: r
f => quarter
if (.not. associated(f, quarter)) error stop 19
r = f(3)
if (r /= 0.75d0) error stop 20
nullify(f)
if (associated(f)) error stop 21
end subroutine

subroutine procedure_then_type_int8
implicit none
procedure() :: f
integer(8), pointer :: f
integer(8), external :: billions
integer(8) :: r
f => billions
if (.not. associated(f, billions)) error stop 22
r = f(3)
if (r /= 3000000000_8) error stop 23
nullify(f)
if (associated(f)) error stop 24
end subroutine

subroutine procedure_then_type_log
implicit none
procedure() :: f
logical, pointer :: f
logical, external :: is_three
logical :: r
f => is_three
if (.not. associated(f, is_three)) error stop 25
r = f(3)
if (r .neqv. .true.) error stop 26
nullify(f)
if (associated(f)) error stop 27
end subroutine

subroutine procedure_then_type_cmplx8
implicit none
procedure() :: f
complex(8), pointer :: f
complex(8), external :: with_one
complex(8) :: r
f => with_one
if (.not. associated(f, with_one)) error stop 28
r = f(3)
if (r /= (3d0, 1d0)) error stop 29
nullify(f)
if (associated(f)) error stop 30
end subroutine

subroutine procedure_then_type_chars
implicit none
procedure() :: f
character(3), pointer :: f
character(3), external :: letters
character(3) :: r
f => letters
if (.not. associated(f, letters)) error stop 31
r = f(3)
if (r /= "ccc") error stop 32
nullify(f)
if (associated(f)) error stop 33
end subroutine

subroutine procedure_then_type_default_real
implicit none
procedure() :: f
real, pointer :: f
real, external :: half
real :: r
f => half
if (.not. associated(f, half)) error stop 34
r = f(3)
if (r /= 1.5) error stop 35
nullify(f)
if (associated(f)) error stop 36
end subroutine

subroutine type_then_pointer_real8
implicit none
real(8) :: f
procedure(), pointer :: f
real(8), external :: quarter
real(8) :: r
f => quarter
if (.not. associated(f, quarter)) error stop 37
r = f(3)
if (r /= 0.75d0) error stop 38
nullify(f)
if (associated(f)) error stop 39
end subroutine

subroutine type_then_pointer_chars
implicit none
character(3) :: f
procedure(), pointer :: f
character(3), external :: letters
character(3) :: r
f => letters
if (.not. associated(f, letters)) error stop 40
r = f(3)
if (r /= "ccc") error stop 41
nullify(f)
if (associated(f)) error stop 42
end subroutine

subroutine pointer_then_type_real8
implicit none
procedure(), pointer :: f
real(8) :: f
real(8), external :: quarter
real(8) :: r
f => quarter
if (.not. associated(f, quarter)) error stop 43
r = f(3)
if (r /= 0.75d0) error stop 44
nullify(f)
if (associated(f)) error stop 45
end subroutine

subroutine pointer_then_type_chars
implicit none
procedure(), pointer :: f
character(3) :: f
character(3), external :: letters
character(3) :: r
f => letters
if (.not. associated(f, letters)) error stop 46
r = f(3)
if (r /= "ccc") error stop 47
nullify(f)
if (associated(f)) error stop 48
end subroutine

subroutine statement_last_real8
implicit none
procedure() :: f
real(8) :: f
pointer :: f
real(8), external :: quarter
real(8) :: r
f => quarter
if (.not. associated(f, quarter)) error stop 49
r = f(3)
if (r /= 0.75d0) error stop 50
nullify(f)
if (associated(f)) error stop 51
end subroutine

subroutine statement_last_chars
implicit none
procedure() :: f
character(3) :: f
pointer :: f
character(3), external :: letters
character(3) :: r
f => letters
if (.not. associated(f, letters)) error stop 52
r = f(3)
if (r /= "ccc") error stop 53
nullify(f)
if (associated(f)) error stop 54
end subroutine

subroutine statement_first_real8
implicit none
pointer :: f
procedure() :: f
real(8) :: f
real(8), external :: quarter
real(8) :: r
f => quarter
if (.not. associated(f, quarter)) error stop 55
r = f(3)
if (r /= 0.75d0) error stop 56
nullify(f)
if (associated(f)) error stop 57
end subroutine

subroutine statement_first_chars
implicit none
pointer :: f
procedure() :: f
character(3) :: f
character(3), external :: letters
character(3) :: r
f => letters
if (.not. associated(f, letters)) error stop 58
r = f(3)
if (r /= "ccc") error stop 59
nullify(f)
if (associated(f)) error stop 60
end subroutine

real(8) function quarter(i)
implicit none
integer, intent(in) :: i
quarter = i/4d0
end function

integer(8) function billions(i)
implicit none
integer, intent(in) :: i
billions = i*1000000000_8
end function

logical function is_three(i)
implicit none
integer, intent(in) :: i
is_three = i == 3
end function

complex(8) function with_one(i)
implicit none
integer, intent(in) :: i
with_one = cmplx(i, 1, 8)
end function

character(3) function letters(i)
implicit none
integer, intent(in) :: i
letters = repeat(achar(96 + i), 3)
end function

real function half(i)
implicit none
integer, intent(in) :: i
half = i/2.
end function
