program test
  integer :: x[*]
  x = 42
  sync all
  print *, x[num_images()]
end program
