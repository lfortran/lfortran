! Separate module accepting external / procedure() dummy callbacks.
module separate_compilation_procedure_pointer_02b_mod
  implicit none
contains
  subroutine run_cb_ext(procname, a, n)
    external :: procname
    integer, intent(in) :: n
    real(8), intent(inout) :: a(n)
    call procname(a, n)
  end subroutine run_cb_ext

  subroutine run_cb_opt(a, n, procname)
    integer, intent(in) :: n
    real(8), intent(inout) :: a(n)
    external :: procname
    optional :: procname
    if (present(procname)) call procname(a, n)
  end subroutine run_cb_opt

  subroutine run_cb_proc(procname, a, n)
    procedure() :: procname
    integer, intent(in) :: n
    real(8), intent(inout) :: a(n)
    call procname(a, n)
  end subroutine run_cb_proc
end module separate_compilation_procedure_pointer_02b_mod
