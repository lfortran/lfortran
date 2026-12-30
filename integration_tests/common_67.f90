! As common_66, but the array has no type declaration.
subroutine clear(k, a)
    common /dims/ n(4)
    dimension a(n(k))
    a = 0
end subroutine

program common_67
    common /dims/ n(4)
    dimension a(10)
    n(1) = 2
    n(2) = 5
    n(3) = 7
    n(4) = 9
    a = 1
    call clear(3, a)
    if (nint(sum(a)) /= 3) error stop 1
    call clear(4, a)
    if (nint(sum(a)) /= 1) error stop 2
end program
