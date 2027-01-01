module read_implied_do_auto_01_m
  implicit none
  character(len=3) :: mod_c(3)
  integer :: mod_g(3)
contains
  subroutine read_internal_int(n, s, out)
    integer, intent(in) :: n
    character(len=*), intent(in) :: s
    integer, intent(out) :: out(n)
    integer :: tmp(n), i
    read (s, *) (tmp(i), i=1, n)
    out = tmp
  end subroutine read_internal_int

  subroutine read_formatted_file(u, n, out)
    integer, intent(in) :: u, n
    integer, intent(out) :: out(n)
    integer :: tmp(n), i
    read (u, *) (tmp(i), i=1, n)
    out = tmp
  end subroutine read_formatted_file

  subroutine read_unformatted_file(u, n, out)
    integer, intent(in) :: u, n
    integer, intent(out) :: out(n)
    integer :: tmp(n), i
    read (u) (tmp(i), i=1, n)
    out = tmp
  end subroutine read_unformatted_file

  subroutine read_auto_types(n)
    integer, intent(in) :: n
    real :: r(n)
    logical :: l(n)
    character(len=3) :: c(n)
    integer :: b(0:n-1)
    integer :: i
    character(len=32) :: s

    s = '1.5 2.5 3.5'
    read (s, *) (r(i), i=1, n)
    if (any(abs(r - [1.5, 2.5, 3.5]) > 1.0e-6)) error stop 10

    s = 'T F T'
    read (s, *) (l(i), i=1, n)
    if (any(l .neqv. [.true., .false., .true.])) error stop 11

    s = 'abc def ghi'
    read (s, *) (c(i), i=1, n)
    if (c(1) /= 'abc' .or. c(2) /= 'def' .or. c(3) /= 'ghi') error stop 12

    c = 'xxx'
    s = 'uvw xyz'
    read (s, *) (c(i), i=2, n)
    if (c(1) /= 'xxx' .or. c(2) /= 'uvw' .or. c(3) /= 'xyz') error stop 13

    b = -1
    s = '40 50 60'
    read (s, *) (b(i), i=0, n - 1)
    if (any(b /= [40, 50, 60])) error stop 14
  end subroutine read_auto_types

  subroutine read_module_arrays(n)
    integer, intent(in) :: n
    integer :: i
    character(len=32) :: s

    mod_c = 'xxx'
    s = 'pqr stu'
    read (s, *) (mod_c(i), i=2, n)
    if (mod_c(1) /= 'xxx' .or. mod_c(2) /= 'pqr' .or. mod_c(3) /= 'stu') error stop 15

    mod_g = 0
    s = '100 200 300'
    associate (a => mod_g)
      read (s, *) (a(i), i=1, n)
    end associate
    if (any(mod_g /= [100, 200, 300])) error stop 16
  end subroutine read_module_arrays
end module read_implied_do_auto_01_m

program read_implied_do_auto_01
  use read_implied_do_auto_01_m
  implicit none
  integer :: a(3), b(5), u

  a = 0
  call read_internal_int(3, '7 8 9', a)
  if (any(a /= [7, 8, 9])) error stop 1

  a = 0
  call read_internal_proc(3, '11 12 13', a)
  if (any(a /= [11, 12, 13])) error stop 2

  open (newunit=u, status='scratch', form='formatted')
  write (u, '(a)') '14 15 16'
  rewind (u)
  a = 0
  call read_formatted_file(u, 3, a)
  close (u)
  if (any(a /= [14, 15, 16])) error stop 3

  open (newunit=u, status='scratch', form='unformatted')
  write (u) [7, 8, 9, 10, 11]
  rewind (u)
  b = 0
  call read_unformatted_file(u, 5, b)
  close (u)
  if (any(b /= [7, 8, 9, 10, 11])) error stop 4

  call read_auto_types(3)
  call read_module_arrays(3)

  print *, 'ok'
contains
  subroutine read_internal_proc(n, s, out)
    integer, intent(in) :: n
    character(len=*), intent(in) :: s
    integer, intent(out) :: out(n)
    integer :: tmp(n), i
    read (s, *) (tmp(i), i=1, n)
    out = tmp
  end subroutine read_internal_proc
end program read_implied_do_auto_01
