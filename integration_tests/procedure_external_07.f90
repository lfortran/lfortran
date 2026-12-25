! SAVE and OPTIONAL on the statement that does not give POINTER, when
! `procedure() :: f` and a type declaration of `f` together declare a procedure
! pointer (#21645). Compiled with --implicit-typing.
program procedure_external_07
implicit none
interface
    subroutine procedure_optional(f, given)
    procedure(real(8)), pointer, optional :: f
    logical, intent(in) :: given
    end subroutine
    subroutine type_optional(f, given)
    procedure(real(8)), pointer, optional :: f
    logical, intent(in) :: given
    end subroutine
end interface
real(8), external :: quarter
procedure(real(8)), pointer :: q
integer :: call_number
do call_number = 1, 2
    call procedure_save(call_number)
    call procedure_save_null(call_number)
    call procedure_save_all(call_number)
    call type_save(call_number)
    call type_save_first(call_number)
    call type_save_both(call_number)
end do
q => quarter
call procedure_optional(q, .true.)
call procedure_optional(given=.false.)
call type_optional(q, .true.)
call type_optional(given=.false.)
print *, "ok"
end program

subroutine procedure_save(call_number)
integer, intent(in) :: call_number
real(8), pointer :: f
procedure(), save :: f
real(8), external :: quarter
if (call_number == 1) f => quarter
if (f(call_number) /= call_number/4d0) error stop 1
end subroutine

subroutine procedure_save_null(call_number)
integer, intent(in) :: call_number
real(8), pointer :: f => null()
procedure(), save :: f
real(8), external :: quarter
if (associated(f) .neqv. call_number == 2) error stop 2
if (call_number == 1) f => quarter
if (f(call_number) /= call_number/4d0) error stop 3
end subroutine

subroutine procedure_save_all(call_number)
save
integer, intent(in) :: call_number
real(8), pointer :: f
procedure(), save :: f
real(8), external :: quarter
if (call_number == 1) f => quarter
if (f(call_number) /= call_number/4d0) error stop 4
end subroutine

subroutine type_save(call_number)
integer, intent(in) :: call_number
procedure(), pointer :: f
real(8), save :: f
real(8), external :: quarter
if (call_number == 1) f => quarter
if (f(call_number) /= call_number/4d0) error stop 5
end subroutine

subroutine type_save_first(call_number)
integer, intent(in) :: call_number
real(8), save :: f
procedure(), pointer :: f
real(8), external :: quarter
if (call_number == 1) f => quarter
if (f(call_number) /= call_number/4d0) error stop 6
end subroutine

subroutine type_save_both(call_number)
integer, intent(in) :: call_number
real(8) :: f
procedure(), pointer, save :: f
real(8), external :: quarter
if (call_number == 1) f => quarter
if (f(call_number) /= call_number/4d0) error stop 7
end subroutine

subroutine procedure_optional(f, given)
logical, intent(in) :: given
real(8), pointer :: f
procedure(), optional :: f
if (present(f) .neqv. given) error stop 8
if (given) then
    if (f(3) /= 0.75d0) error stop 9
end if
end subroutine

subroutine type_optional(f, given)
logical, intent(in) :: given
procedure(), pointer :: f
real(8), optional :: f
if (present(f) .neqv. given) error stop 10
if (given) then
    if (f(3) /= 0.75d0) error stop 11
end if
end subroutine

real(8) function quarter(i)
implicit none
integer, intent(in) :: i
quarter = i/4d0
end function
