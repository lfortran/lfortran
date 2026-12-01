program computed_goto_non_integer_01
    implicit none
    real :: r = 2.0
    goto (10, 20) r
10  print *, 'one'
    stop
20  print *, 'two'
end program computed_goto_non_integer_01
