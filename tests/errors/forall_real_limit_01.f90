program fw03p
  implicit none
  integer :: a(5), i
  forall (i=1.0:5.0) a(i) = i
  forall (i=1:5:1.5)
    a(i) = i
  end forall
end program fw03p
