module select_type_72_mod
   implicit none
contains
   subroutine outer(attr)
      class(*), intent(in) :: attr(:)
      call inner(attr, [7, 8])
   end subroutine outer

   subroutine inner(attr, k)
      class(*), intent(in) :: attr(:)
      integer, intent(in) :: k(:)
      character(len=20) :: c
      if (size(attr) /= 3) error stop 1
      if (size(k) /= 2) error stop 5
      select type (attr)
      type is (character(len=*))
         if (size(attr) /= 3) error stop 2
         c = attr(3)
      class default
         error stop 3
      end select
      if (c /= 'ccc') error stop 4
   end subroutine inner
end module select_type_72_mod

program select_type_72
   use select_type_72_mod
   implicit none
   character(len=20) :: s(3)
   s = ['aaa', 'bbb', 'ccc']
   call outer(s)
end program select_type_72
