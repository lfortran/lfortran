program assign_goto_kind_01
! The variable of ASSIGN and assigned GO TO statements keeps its kind: with
! -fdefault-integer-8 it is integer(8), declared, implicitly typed or
! equivalenced.
integer :: n, x(2), e
equivalence (e, x(1))
integer :: m
integer(8) :: k
m = 5
assign 20 to n
go to n
error stop
20 assign 30 to n
go to n, (10, 30)
10 error stop
30 assign 40 to e
go to e, (10, 40)
error stop
40 n = huge(n)
if (n /= huge(m)) error stop
go to 60
50 go to label, (10, 70)
60 assign 70 to label
go to 50
error stop
70 k = 5
if (m /= k) error stop
end program
