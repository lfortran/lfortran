program string_concat_01
    ! Character concatenation (//) of runtime values
    implicit none
    character(len=5) :: a, b
    character(len=10) :: c
    character(len=11) :: d
    a = "hello"
    b = "world"
    c = a // b
    print *, c
    if (c /= "helloworld") error stop
    d = a // " " // b
    print *, d
    if (d /= "hello world") error stop
    if (len(a // b) /= 10) error stop
    if (b // a /= "worldhello") error stop
end program
