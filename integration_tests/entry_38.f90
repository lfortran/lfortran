! EQUIVALENCE in procedures with ENTRY points
subroutine entry_38_sub(n)
    implicit none
    integer, intent(in) :: n
    integer :: i, first, second, third, all_three(3), total
    real :: r
    integer :: bits
    save all_three, first, second, third, total
    equivalence (all_three(1), first), (all_three(2), second)
    equivalence (all_three(3), third)
    equivalence (r, bits)
    data total /100/
    first = n
    second = n + 1
    third = n + 2
    return
    entry entry_38_sub_a(i)
    ! Values that a call to another entry point left
    if (all_three(1) /= 10) error stop
    if (all_three(2) /= 11) error stop
    if (all_three(3) /= 12) error stop
    all_three(2) = i
    if (second /= i) error stop
    total = total + sum(all_three)
    return
    entry entry_38_sub_b()
    if (second /= 50) error stop
    if (total /= 172) error stop
    r = 1.0
    if (bits /= 1065353216) error stop
end subroutine

integer function entry_38_fun(n)
    implicit none
    integer, intent(in) :: n
    integer :: entry_38_fun_a, a(4), b(2, 2)
    equivalence (a(1), b(1, 1))
    a = [n, n + 1, n + 2, n + 3]
    entry_38_fun = b(2, 2)
    return
    entry entry_38_fun_a(n)
    b = n
    b(1, 2) = 1
    entry_38_fun_a = a(3)*100 + a(4)
end function

program entry_38
    implicit none
    integer, external :: entry_38_fun, entry_38_fun_a
    call entry_38_sub(10)
    call entry_38_sub_a(50)
    call entry_38_sub_b()
    if (entry_38_fun(5) /= 8) error stop
    if (entry_38_fun_a(7) /= 107) error stop
    print *, "ok"
end program
