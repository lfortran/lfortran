! Elements of arrays of all integer kinds as file units.
program file_unit_element_01
  implicit none
  integer(1) :: u1(2)
  integer(2) :: u2(2)
  integer(4) :: u4(2)
  integer(8) :: u8(2)
  integer :: k, n(4), i
  type :: t
    integer(2) :: u(2)
  end type
  type(t) :: c
  open(newunit=k, status="scratch")
  close(k)
  u1 = [71_1, 72_1]
  u2 = [73_2, 74_2]
  u4 = [75, 76]
  u8 = [77_8, 78_8]
  c%u = [79_2, 80_2]
  i = 2
  open(unit=u1(i), status="scratch")
  open(unit=u2(i), status="scratch")
  open(unit=u4(i), status="scratch")
  open(unit=u8(i), status="scratch")
  open(unit=c%u(i), status="scratch")
  write(u1(i), *) 11
  write(u2(i), *) 12
  write(u4(i), *) 13
  write(u8(i), *) 14
  write(c%u(i), *) 15
  rewind(u1(i)); rewind(u2(i)); rewind(u4(i)); rewind(u8(i)); rewind(c%u(i))
  read(u1(i), *) n(1)
  read(u2(i), *) n(2)
  read(u4(i), *) n(3)
  read(u8(i), *) n(4)
  if (any(n /= [11, 12, 13, 14])) error stop 1
  read(c%u(i), *) k
  if (k /= 15) error stop 2
  close(u1(i)); close(u2(i)); close(u4(i)); close(u8(i)); close(c%u(i))
  print *, "ok"
end program
