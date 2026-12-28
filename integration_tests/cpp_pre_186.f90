program cpp_pre_186
implicit none
integer :: k
k = 0

! Basic ASCII character constants
#if 'A' == 65
k = k + 1
#else
error stop 1
#endif

#if '0' == 48 && '9' - '0' == 9 && 'Z' - 'A' == 25
k = k + 1
#else
error stop 2
#endif

! #elif with character constants
#if 'A' == 66
error stop 3
#elif 'a' == 97
k = k + 1
#else
error stop 4
#endif

! Standard C escape sequences
#if '\n' == 10 && '\t' == 9 && '\r' == 13
k = k + 1
#else
error stop 5
#endif

#if '\\' == 92 && '\'' == 39 && '\"' == 34 && '\?' == 63
k = k + 1
#else
error stop 6
#endif

#if '\a' == 7 && '\b' == 8 && '\f' == 12 && '\v' == 11
k = k + 1
#else
error stop 7
#endif

! Null, octal, and hexadecimal escape sequences
#if '\0' == 0 && '\07' == 7 && '\101' == 'A' && '\x41' == 'A' && '\x0a' == '\n'
k = k + 1
#else
error stop 8
#endif

! Macro expanding to a character constant
#define CHAR_A 'A'
#define ESC_QUOTE '\''
#if CHAR_A == 65 && CHAR_A + 1 == 'B' && ESC_QUOTE == 39
k = k + 1
#else
error stop 9
#endif

! Multi-character constant
#if 'AB' == ((65 << 8) | 66)
k = k + 1
#else
error stop 10
#endif

if (k /= 9) error stop 11
print *, k
end program cpp_pre_186
