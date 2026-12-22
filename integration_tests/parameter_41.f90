program parameter_41
   use parameter_41_mod, only: cgto_type, maxl, msao, neg, mat, shifted, &
      & overlap_cgto, make_from_mod
   implicit none

   integer, parameter :: local_msao(0:maxl) = [1, 3, 5, 7, 9, 11, 13]
   integer, parameter :: local_neg(-2:2) = [10, 20, 30, 40, 50]
   integer, parameter :: local_mat(0:2, -1:1) = reshape([1, 2, 3, 4, 5, 6, 7, 8, 9], [3, 3])

   type(cgto_type) :: ci, cj
   real :: ov1(1, 1), ov3(3, 1), y1(1), y3(3)
   integer :: l, i, j
   integer :: sec1(3), sec2(3), sec2d(2, 2)

   ! Compile-time indexing
   if (msao(0) /= 1) error stop 1
   if (msao(6) /= 13) error stop 2
   if (neg(-2) /= 10) error stop 3
   if (neg(2) /= 50) error stop 4
   if (mat(0, -1) /= 1) error stop 5
   if (mat(2, 1) /= 9) error stop 6
   if (shifted(-2) /= 2) error stop 7
   if (shifted(2) /= 10) error stop 8

   ! Bounds queries
   if (lbound(msao, 1) /= 0 .or. ubound(msao, 1) /= 6) error stop 9
   if (lbound(neg, 1) /= -2 .or. ubound(neg, 1) /= 2) error stop 10
   if (lbound(mat, 1) /= 0 .or. ubound(mat, 1) /= 2) error stop 11
   if (lbound(mat, 2) /= -1 .or. ubound(mat, 2) /= 1) error stop 12
   if (lbound(shifted, 1) /= -2 .or. ubound(shifted, 1) /= 2) error stop 13

   ! Runtime indexing
   l = 0
   if (msao(l) /= 1) error stop 14
   if (local_msao(l) /= 1) error stop 15
   l = 3
   if (msao(l) /= 7) error stop 16
   i = -2
   if (neg(i) /= 10) error stop 17
   if (local_neg(i) /= 10) error stop 18
   if (shifted(i) /= 2) error stop 19
   i = 0; j = -1
   if (mat(i, j) /= 1) error stop 20
   if (local_mat(i, j) /= 1) error stop 21
   i = 2; j = 1
   if (mat(i, j) /= 9) error stop 22

   ! Array sections with runtime bounds
   l = 2
   sec1 = msao(0:l)
   if (any(sec1 /= [1, 3, 5])) error stop 23
   sec1 = local_msao(0:l)
   if (any(sec1 /= [1, 3, 5])) error stop 24
   i = 0
   sec2 = neg(-2:i)
   if (any(sec2 /= [10, 20, 30])) error stop 25
   sec2 = local_neg(-2:i)
   if (any(sec2 /= [10, 20, 30])) error stop 26
   j = 0
   sec2d = mat(0:1, -1:j)
   if (any(sec2d /= reshape([1, 2, 4, 5], [2, 2]))) error stop 27

   ! Explicit-shape dummy dimensions indexing module parameter array (separate compilation)
   ci%ang = 0
   cj%ang = 0
   ov1 = 0.0
   call overlap_cgto(cj, ci, ov1)
   if (abs(ov1(1, 1) - 1.0) > 1e-6) error stop 28

   cj%ang = 1
   ov3 = 0.0
   call overlap_cgto(cj, ci, ov3)
   if (any(abs(ov3 - 1.0) > 1e-6)) error stop 29

   ! Function result shape indexing module and local parameter arrays
   l = 0
   y1 = make_from_mod(l) + 1.0
   if (abs(y1(1) - 4.0) > 1e-6) error stop 30
   y1 = make_from_local(l) + 1.0
   if (abs(y1(1) - 43.0) > 1e-6) error stop 31

   l = 1
   y3 = make_from_mod(l) + 1.0
   if (any(abs(y3 - 4.0) > 1e-6)) error stop 32
   y3 = make_from_local(l) + 1.0
   if (any(abs(y3 - 43.0) > 1e-6)) error stop 33

contains

   function make_from_local(l) result(res)
      integer, intent(in) :: l
      real :: res(local_msao(l))
      res = 42.0
   end function make_from_local

end program parameter_41
