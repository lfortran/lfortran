program format_130
  implicit none
  character(len=64) :: buf, buf2
  character(len=3) :: adv
  integer :: u, u1, u2, sz, ios

  ! 1. Trailing 1x with advance='no' (fast path)
  open(newunit=u, status='scratch')
  write(u, '(A2,1x)', advance='no') 'ab'
  write(u, '(A2,1x)', advance='no') 'cd'
  write(u, '(A2)') 'ef'
  rewind(u)
  read(u, '(A)') buf
  close(u)
  if (trim(buf) /= 'ab cd ef') error stop 1

  ! 2. Trailing 1x in multi-descriptor format with advance='no'
  open(newunit=u, status='scratch')
  write(u, '(A7,",",I2.2,A2,1x)', advance='no') 'channel', 1, 'ok'
  write(u, '(A7,",",I2.2,A2,1x)', advance='no') 'channel', 2, 'ok'
  write(u, '(A3)') 'end'
  rewind(u)
  read(u, '(A)') buf
  close(u)
  if (trim(buf) /= 'channel,01ok channel,02ok end') error stop 2

  ! 3. Multi-space nX, TR, and T positioning with advance='no'
  open(newunit=u, status='scratch')
  write(u, '(A2,3x)', advance='no') 'ab'
  write(u, '(A2,TR3)', advance='no') 'cd'
  write(u, '(A2,T6)', advance='no') 'ef'
  write(u, '(A2)') 'gh'
  rewind(u)
  read(u, '(A)') buf
  close(u)
  if (trim(buf) /= 'ab   cd   ef   gh') error stop 3

  ! 4. Exhausted item list before next data edit descriptor and colon editing
  open(newunit=u, status='scratch')
  write(u, '(A2,1x,A2)', advance='no') 'ab'
  write(u, '(A2,1x,:,A2)', advance='no') 'cd'
  write(u, '(A2,:,1x,A2)', advance='no') 'ef'
  write(u, '(A2)') 'gh'
  rewind(u)
  read(u, '(A)') buf
  close(u)
  if (trim(buf) /= 'ab cd efgh') error stop 4

  ! 5. Positioning-only non-advancing writes and consecutive pending spaces
  open(newunit=u, status='scratch')
  write(u, '(3x)', advance='no')
  write(u, '(A2,1x)', advance='no') 'ab'
  write(u, '(2x)', advance='no')
  write(u, '(A2)') 'cd'
  rewind(u)
  read(u, '(A)') buf
  close(u)
  if (buf(1:10) /= '   ab   cd') error stop 5
  if (len_trim(buf) /= 10) error stop 6

  ! 6. Slash record separator combined with trailing nX and advance='no'
  open(newunit=u, status='scratch')
  write(u, '(A2,1x,/,A2,1x)', advance='no') 'ab', 'cd'
  write(u, '(A2)') 'ef'
  rewind(u)
  read(u, '(A)') buf
  read(u, '(A)') buf2
  close(u)
  if (trim(buf) /= 'ab') error stop 7
  if (trim(buf2) /= 'cd ef') error stop 8

  open(newunit=u, status='scratch')
  write(u, '(A2,1x,/,2x)', advance='no') 'ab'
  write(u, '(A2)') 'cd'
  rewind(u)
  read(u, '(A)') buf
  read(u, '(A)') buf2
  close(u)
  if (trim(buf) /= 'ab') error stop 9
  if (buf2(1:4) /= '  cd' .or. len_trim(buf2) /= 4) error stop 10

  ! 7. Non-advancing write with trailing nX followed by slash on next write
  open(newunit=u, status='scratch')
  write(u, '(A2,3x)', advance='no') 'ab'
  write(u, '(/,A2)') 'cd'
  rewind(u)
  read(u, '(A)') buf
  read(u, '(A)') buf2
  close(u)
  if (trim(buf) /= 'ab') error stop 11
  if (trim(buf2) /= 'cd') error stop 12

  ! 8. TL positioning followed by a field and trailing 1x, and trailing TL
  open(newunit=u, status='scratch')
  write(u, '(A2,3x,TL1,A1,1x)', advance='no') 'ab', 'z'
  write(u, '(A2)') 'cd'
  rewind(u)
  read(u, '(A)') buf
  close(u)
  if (trim(buf) /= 'ab  z cd') error stop 13

  open(newunit=u, status='scratch')
  write(u, '(A4,TL2)', advance='no') 'abcd'
  write(u, '(A2)') 'XY'
  rewind(u)
  read(u, '(A)') buf
  close(u)
  if (trim(buf) /= 'abcdXY') error stop 14

  ! 9. Runtime advance= variable (both 'no' and 'yes')
  open(newunit=u, status='scratch')
  adv = 'no'
  write(u, '(A2,2x)', advance=adv) 'ab'
  adv = 'yes'
  write(u, '(A2,3x)', advance=adv) 'cd'
  rewind(u)
  read(u, '(A)', advance='no', size=sz, iostat=ios) buf
  close(u)
  if (trim(buf) /= 'ab  cd') error stop 15
  if (sz /= 6) error stop 16

  ! 10. Per-unit isolation across interleaved non-advancing writes
  open(newunit=u1, status='scratch')
  open(newunit=u2, status='scratch')
  write(u1, '(A2,1x)', advance='no') 'a1'
  write(u2, '(A2,3x)', advance='no') 'b1'
  write(u1, '(A2)') 'a2'
  write(u2, '(A2)') 'b2'
  rewind(u1)
  rewind(u2)
  read(u1, '(A)') buf
  read(u2, '(A)') buf2
  close(u1)
  close(u2)
  if (trim(buf) /= 'a1 a2') error stop 17
  if (trim(buf2) /= 'b1   b2') error stop 18

  ! 11. advance='yes' still does not emit trailing nX blanks
  open(newunit=u, status='scratch')
  write(u, '(A2,4x)', advance='yes') 'xy'
  rewind(u)
  read(u, '(A)', advance='no', size=sz, iostat=ios) buf
  close(u)
  if (trim(buf) /= 'xy' .or. sz /= 2) error stop 19

  ! 12. Standard output (unit=*) non-advancing write with trailing 1x
  write(*, '(A2,1x)', advance='no') 'ok'
  write(*, '(A4)') 'done'
end program
