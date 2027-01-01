module parameter_41_mod
   implicit none
   private
   public :: cgto_type, maxl, msao, neg, mat, shifted, overlap_cgto, make_from_mod

   type :: cgto_type
      integer :: ang = 0
   end type cgto_type

   integer, parameter :: maxl = 6
   integer, parameter :: msao(0:maxl) = [1, 3, 5, 7, 9, 11, 13]
   integer, parameter :: neg(-2:2) = [10, 20, 30, 40, 50]
   integer, parameter :: mat(0:2, -1:1) = reshape([1, 2, 3, 4, 5, 6, 7, 8, 9], [3, 3])
   integer, parameter :: lb = -2
   integer, parameter :: shifted(lb:lb+4) = [2, 4, 6, 8, 10]
   integer, parameter :: msao_copy(-2:4) = msao

contains

   subroutine fill_2d(a)
      real, intent(out) :: a(:, :)
      a = 1.0
   end subroutine fill_2d

   subroutine overlap_cgto(cgtoj, cgtoi, overlap)
      type(cgto_type), intent(in) :: cgtoj, cgtoi
      real, intent(out) :: overlap(msao(cgtoj%ang), msao(cgtoi%ang))
      call fill_2d(overlap)
   end subroutine overlap_cgto

   function make_from_mod(l) result(res)
      integer, intent(in) :: l
      real :: res(msao(l))
      res = 3.0
   end function make_from_mod

end module parameter_41_mod
