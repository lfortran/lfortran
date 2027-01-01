! The old-style length selector `character*len` may be followed by a comma
! when the declaration has no `::` (F2023 R723).
subroutine set_str(str, n)
  implicit none
  character*(*), str
  integer, intent(out) :: n
  n = len(str)
end subroutine

program character_40
  implicit none
  character*10, a, b
  character*(4), c
  integer :: n
  a = "hello"
  b = a
  c = "abcdefgh"
  if (len(a) /= 10) error stop
  if (b /= "hello") error stop
  if (len(c) /= 4) error stop
  if (c /= "abcd") error stop
  call set_str("xyz", n)
  if (n /= 3) error stop
  print *, a, c, n
end program
