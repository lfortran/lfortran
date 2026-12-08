program submodule_70
    use submodule_70_m
    implicit none
    type(t) :: a, b
    character(len=16) :: buf1, buf2
    a = t(42)
    b = t(99)
    call do_write_parent(a, buf1)
    call do_write_sub(b, buf2)
    print *, trim(buf1), " ", trim(buf2)
    if (trim(buf1) /= "42") error stop 1
    if (trim(buf2) /= "99") error stop 2
end program
