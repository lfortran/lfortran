program arrays_op_38
    implicit none
    character(len=10), allocatable :: a(:), b(:)
    allocate(a(2), b(2))
    a = "          "
    b(1) = "hello"
    b(2) = "world"
    a(:)(:) = b(:)(:)
    print *, trim(a(1)), " ", trim(a(2))
    if (a(1) /= "hello     " .or. a(2) /= "world     ") error stop

    a(:)(2:4) = b(:)(1:3)
    if (a(1)(1:5) /= "hhelo" .or. a(2)(1:5) /= "wword") error stop

    deallocate(a, b)
end program arrays_op_38
