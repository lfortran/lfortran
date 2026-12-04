      program cpp_pre_121
c     Directive lines inside a continued fixed-form character literal
      implicit none
      character(*), parameter :: s1 = 'ab
#ifdef CPP_PRE_121_UNDEFINED
     &cd
#else
     &ef
#endif
     &gh'
      character(*), parameter :: s2 = "ab
#define CPP_PRE_121_VAL 42
     &cd"
      if (s1(1:2) /= 'ab') error stop
      if (s1(len(s1)-1:) /= 'gh') error stop
      if (index(s1, 'ef') == 0) error stop
      if (index(s1, 'cd') /= 0) error stop
      if (index(s1, '#') /= 0) error stop
      if (s2(1:2) /= 'ab') error stop
      if (s2(len(s2)-1:) /= 'cd') error stop
      if (index(s2, '#') /= 0) error stop
      if (CPP_PRE_121_VAL /= 42) error stop
      print *, len(s1), len(s2)
      end program
