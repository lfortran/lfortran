! A same-file external named `dble` must not satisfy `procedure(dble)` in
! another program unit; `dble` is an intrinsic procedure that is not allowed in
! a procedure declaration statement (#19472).

integer function dble(i)
    implicit none
    integer, intent(in) :: i
    dble = i * 10
end function dble

module procedure_dble_external_01_m
    implicit none
    procedure(dble), pointer :: f
end module procedure_dble_external_01_m

subroutine procedure_dble_external_01_s()
    implicit none
    procedure(dble), pointer :: f
    f => null()
end subroutine procedure_dble_external_01_s

program procedure_dble_external_01
    implicit none
    procedure(dble), pointer :: f
    f => null()
end program procedure_dble_external_01
