program write_56
    ! Formatted WRITE statements whose format holds only character
    ! literals and that have no data items (#17008)
    implicit none
    character(len=10) :: buf
    write(*, '("ASCII")')
    write(*, '("ASCII")')
    write(buf, '("abc")')
    if (buf /= "abc") error stop
    write(buf, '("de", "f")')
    if (buf /= "def") error stop
end program
