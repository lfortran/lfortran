program separate_compilation_procedure_pointer_02
  use separate_compilation_procedure_pointer_02a_mod, only: psub, pfn, holder_t, my_sub2, step_saved
  use separate_compilation_procedure_pointer_02b_mod, only: run_cb_ext, run_cb_opt, run_cb_proc
  implicit none
  type(holder_t) :: h
  real(8) :: x(3)

  x = [1.0d0, 2.0d0, 3.0d0]

  call psub(x, 3)
  if (any(abs(x - [2.0d0, 3.0d0, 4.0d0]) > 1.0d-12)) error stop 1

  call run_cb_ext(psub, x, 3)
  if (any(abs(x - [3.0d0, 4.0d0, 5.0d0]) > 1.0d-12)) error stop 2

  call run_cb_opt(x, 3, procname=psub)
  if (any(abs(x - [4.0d0, 5.0d0, 6.0d0]) > 1.0d-12)) error stop 3

  call run_cb_proc(psub, x, 3)
  if (any(abs(x - [5.0d0, 6.0d0, 7.0d0]) > 1.0d-12)) error stop 4

  call h%p(x, 3)
  if (any(abs(x - [6.0d0, 7.0d0, 8.0d0]) > 1.0d-12)) error stop 5

  call run_cb_ext(h%p, x, 3)
  if (any(abs(x - [7.0d0, 8.0d0, 9.0d0]) > 1.0d-12)) error stop 6

  call step_saved(x, 3)
  if (any(abs(x - [8.0d0, 9.0d0, 10.0d0]) > 1.0d-12)) error stop 7
  call step_saved(x, 3)
  if (any(abs(x - [16.0d0, 18.0d0, 20.0d0]) > 1.0d-12)) error stop 8

  psub => my_sub2
  call run_cb_ext(psub, x, 3)
  if (any(abs(x - [32.0d0, 36.0d0, 40.0d0]) > 1.0d-12)) error stop 9

  if (pfn(5) /= 12) error stop 10

  print *, "ok", x, pfn(5)
end program separate_compilation_procedure_pointer_02
