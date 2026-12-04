c     The extra files fixed_form_empty_01b.f90 (only comment lines) and
c     fixed_form_empty_01c.f90 (empty after preprocessing) contain no
c     program units; each must compile to an empty object file.
      program fixed_form_empty_01
      implicit none
      integer :: i
      i = 42
      if (i /= 42) error stop
      print *, 'ok'
      end program
