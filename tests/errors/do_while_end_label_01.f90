! The label of the END DO of a DO WHILE loop is a statement label of the loop
subroutine do_while_end_label_duplicate(n)
    integer, intent(inout) :: n
    do while (n < 3)
        n = n + 1
        if (n == 2) goto 100
100     continue
100 end do  ! {Error} duplicate statement label 100
end subroutine

subroutine do_while_end_label_outside(n)
    integer, intent(inout) :: n
    if (n > 5) goto 100  ! {Error} branch to label 100 enters a DO loop from outside it
    do while (n < 3)
        n = n + 1
100 end do
end subroutine
