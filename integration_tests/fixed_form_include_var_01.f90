      program fixed_form_include_var_01
      implicit none
      integer include, included, include_arr(2)
      include = 3
      if (include .ne. 3) error stop 1
      INCLUDE = include + 2
      if (include .ne. 5) error stop 2
      INCLUDED = 1
      if (included .ne. 1) error stop 3
      included = included + 4
      if (included .ne. 5) error stop 4
      include_arr(1) = 10
      include_arr(2) = include + included
      if (include_arr(1) .ne. 10) error stop 5
      if (include_arr(2) .ne. 10) error stop 6
      call test_array_include()
      print *, 'ok'
      contains
      subroutine test_array_include()
      integer include(2)
      include(1) = 7
      include(2) = 8
      if (include(1) .ne. 7) error stop 7
      if (include(2) .ne. 8) error stop 8
      end subroutine test_array_include
      end program fixed_form_include_var_01
