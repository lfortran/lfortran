program computed_goto_non_integer_02
    implicit none
    integer :: a(2) = [1, 2]
    goto (10, 20) a
10  print *, 'one'
    stop
20  print *, 'two'
end program computed_goto_non_integer_02
