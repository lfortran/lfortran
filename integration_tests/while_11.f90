program while_11
! DO <label> WHILE in free form
implicit none
integer :: i, j, n
character(8) :: s

! The label is on a CONTINUE
s = "abc"
i = len(s) + 1
do 10 while (i > 1)
    i = i - 1
    if (s(i:i) /= " ") goto 20
10 continue
error stop 1
20 if (i /= 3) error stop 2

! The label is on the END DO; a branch to it starts the next iteration
i = 0
n = 0
do 30, while (i < 5)
    i = i + 1
    if (i == 3) goto 30
    n = n + i
30 end do
if (i /= 5) error stop 3
if (n /= 12) error stop 4

! The loops share the terminal statement
n = 0
do 40 i = 1, 3
    j = 0
    do 40 while (j < i)
        j = j + 1
        if (j == 2) goto 40
        n = n + 10*i + j
40 continue
if (n /= 10 + 1 + 20 + 1 + 30 + 1 + 30 + 3) error stop 5

n = 0
i = 0
do 50 while (i < 3)
    i = i + 1
    do 50 j = 1, i
        if (j == 2) goto 50
        n = n + 10*i + j
50 continue
if (n /= 96) error stop 6

! EXIT and CYCLE
n = 0
i = 0
do 60 while (.true.)
    i = i + 1
    if (i == 2) cycle
    if (i > 4) exit
    n = n + i
60 end do
if (n /= 8) error stop 7
end program
