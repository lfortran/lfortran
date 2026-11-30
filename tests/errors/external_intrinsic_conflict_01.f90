program p
   implicit none
   intrinsic :: sin, cos
   external :: sin
   real, external :: cos
   real, intrinsic, external :: tan
end program p
