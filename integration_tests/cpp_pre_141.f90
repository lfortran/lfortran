      program cpp_pre_141
! A fixed-form comment line between the continuation lines of a
! character literal does not close the literal, even if it contains
! the literal's quote
! (a "!" in column 6 is a continuation mark, not a comment)
      implicit none
#define FOO 7
      character(*), parameter :: s1 = "a
c a comment with "quote
     &cd"
      character(*), parameter :: s2 = 'a
* a comment with 'quote
C another comment with 'quote
     &cd'
      character(*), parameter :: s3 = "a
! a comment with "quote
   ! an indented comment with "quote
     &cd"
      character(*), parameter :: s4 = "a
c a comment with "quote
     !cd"
      integer :: i
      i = FOO
      call check(s1)
      call check(s2)
      call check(s3)
      call check(s4)
      if (i /= 7) error stop
      print *, i
      contains
      subroutine check(s)
      character(*), intent(in) :: s
      if (s(1:1) /= "a") error stop
      if (s(len(s)-1:) /= "cd") error stop
      if (len_trim(s(2:len(s)-2)) /= 0) error stop
      end subroutine
      end program
