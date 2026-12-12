program string_concat_02
    ! Character concatenation (//) with conditional-expression operands
    implicit none
    logical :: f
    character(len=2) :: a, b, c
    character(len=4) :: r
    a = "ab"
    b = "cd"
    c = "ef"
    f = .true.
    r = (f ? a : b) // c
    print *, r
    if (r /= "abef") error stop
    r = c // (f ? a : b)
    print *, r
    if (r /= "efab") error stop
    f = .false.
    r = (f ? a : b) // c
    if (r /= "cdef") error stop
    r = c // (f ? a : b)
    if (r /= "efcd") error stop
end program
