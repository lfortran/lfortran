! Explicit complex(4) does not follow -fdefault-real-8. real() with no
! KIND returns that kind, including when the argument is an array.
program default_real_8_04
    implicit none
    complex(4) :: c4(3)

    if (kind(real(c4)) /= 4) error stop "complex(4) array"
    print *, "ok"
end program
