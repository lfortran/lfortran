program c_string_print_01
    implicit none
    character(10) :: s
    character(len=:), allocatable :: alloc_str, adj_str

    s = "   abc"
    adj_str = adjustl(s)
    if (adj_str /= "abc       ") error stop
    print *, adjustl(s)
    print '(a)', adjustl(s)

    alloc_str = "hello"
    if (alloc_str /= "hello") error stop
    print *, alloc_str
    print *, "msg:", alloc_str
    print '(a)', alloc_str
    print *, trim(s)
end program
