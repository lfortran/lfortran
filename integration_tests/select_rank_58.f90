module select_rank_58_mod
   ! A character selector in the `rank (*)` block of SELECT RANK: a section of
   ! it is an array section, not a substring.
   implicit none
contains
   function join(a) result(s)
      character(*), intent(in) :: a(:)
      character(len(a) * size(a)) :: s
      integer :: i
      do i = 1, size(a)
         s((i - 1) * len(a) + 1:i * len(a)) = a(i)
      end do
   end function

   subroutine read_only(b)
      character(*), intent(in) :: b(..)
      character(3) :: c(3)
      character(4) :: d(2)
      logical :: eq(2)
      select rank (b)
      rank (*)
         if (len(b) /= 3) error stop "len(b)"
         if (b(1) // b(4) /= "abcjkl") error stop "b(1) // b(4)"
         c = b(1:3)
         if (any(c /= ["abc", "def", "ghi"])) error stop "c = b(1:3)"
         if (any(b(2:4) /= ["def", "ghi", "jkl"])) error stop "b(2:4)"
         if (.not. any(b(1:4) == "jkl")) error stop "any(b(1:4) == ...)"
         eq = b(2:3) == ["def", "ghi"]
         if (.not. all(eq)) error stop "b(2:3) == [...]"
         d = b(1:2) // "-"
         if (any(d /= ["abc-", "def-"])) error stop "b(1:2) // ..."
         if (join(b(2:4)) /= "defghijkl") error stop "b(2:4) to a(:)"
         if (join(b(4:1:-2)) /= "jkldef") error stop "b(4:1:-2) to a(:)"
         if (b(2)(2:3) /= "ef") error stop "b(2)(2:3)"
      rank default
         error stop "read_only: rank default"
      end select
   end subroutine

   subroutine write_some(b)
      character(5), intent(inout) :: b(..)
      select rank (b)
      rank (*)
         b(2) = "zz"
         b(3)(2:2) = "Q"
         if (any(b(1:4) /= ["aaaaa", "zz   ", "cQccc", "ddddd"])) error stop "b(1:4)"
         b(3:4) = ["x", "y"]
      rank default
         error stop "write_some: rank default"
      end select
   end subroutine

   subroutine assumed_length(a)
      character(*), intent(in) :: a(*)
      call read_only(a)
   end subroutine

   subroutine fixed_length(a)
      character(5), intent(inout) :: a(2, *)
      call write_some(a)
   end subroutine
end module

program select_rank_58
   use select_rank_58_mod
   implicit none
   character(3) :: c3(4)
   character(5) :: c5(2, 2)
   c3 = ["abc", "def", "ghi", "jkl"]
   c5 = reshape(["aaaaa", "bbbbb", "ccccc", "ddddd"], [2, 2])
   call assumed_length(c3)
   call fixed_length(c5)
   if (any(c5 /= reshape(["aaaaa", "zz   ", "x    ", "y    "], [2, 2]))) &
      error stop "c5 after write_some"
   print *, "ok"
end program
