program cpp_pre_120
! Directive lines inside a continued character literal are processed
implicit none
character(*), parameter :: s1 = "a&
#ifdef CPP_PRE_120_UNDEFINED
&b&
#else
&c&
#endif
&d"
character(*), parameter :: s2 = 'a&
#if 0
&b&
#elif 1
&c&
#else
&d&
#endif
&e'
character(*), parameter :: s3 = "a&
#define CPP_PRE_120_VAL 42
&b"
character(*), parameter :: s4 = "a&
#ifndef CPP_PRE_120_UNDEFINED
&b"
#else
&c&
&d"
#endif
character(*), parameter :: s5 = "it""s&
#if 1
&""&
#endif
&x"
if (s1 /= "acd") error stop
if (s2 /= "ace") error stop
if (s3 /= "ab") error stop
if (CPP_PRE_120_VAL /= 42) error stop
if (s4 /= "ab") error stop
if (s5 /= 'it"s"x') error stop
print *, s1, s2, s3, s4, s5
end program
