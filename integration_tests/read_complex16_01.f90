! List-directed READ of complex(16) values without parentheses, an extension
! that GFortran rejects. A comma, a slash or the end of the record ends the
! imaginary part as for complex(8).
program read_complex16_01
implicit none
integer, parameter :: qp = selected_real_kind(30)
complex(qp) :: a, b, z(2)
complex(kind(1.d0)) :: c, d
integer :: u, i, ios(2)
logical :: same
open(newunit=u, status='scratch')
write(u, '(a)') '1 2,5 6', '1 2,(5,6)', '1 2/', '1 2/7 8', '1 2 5 6', '1 2 , 5 6', &
    '1,2 5,6', '1.5q0 2.5d0,(3,4)', '1 (5,6)', '9 9 9 9'
rewind(u)
do i = 1, 10
    a = -7
    b = -7
    read(u, *, iostat=ios(1)) a, b
    backspace(u)
    c = -7
    d = -7
    read(u, *, iostat=ios(2)) c, d
    same = (ios(1) == 0) .eqv. (ios(2) == 0)
    if (ios(1) == 0) same = same .and. a == c .and. b == d
    if (.not. same) then
        print *, i, ios, a, b, c, d
        error stop 1
    end if
    select case (i)
    case (1, 2, 5, 6, 7)
        if (ios(1) /= 0 .or. a /= (1, 2) .or. b /= (5, 6)) error stop 2
    case (3, 4)
        if (ios(1) /= 0 .or. a /= (1, 2) .or. b /= -7) error stop 3
    end select
end do
! The digits beyond those of real(8), and an array
rewind(u)
write(u, '(a)') '0.1 0.2,0.3d0 0.4q0'
rewind(u)
read(u, *) z
if (z(1) /= (0.1_qp, 0.2_qp) .or. z(2) /= (0.3_qp, 0.4_qp)) error stop 4
close(u)
print *, 'ok'
end program
