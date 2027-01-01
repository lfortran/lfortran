! The loop variable of an implied do loop with character items whose parts have
! a length that depends on it: the variable of the same name keeps its value
module implied_do_initial_value_scope_03_m
    implicit none
    integer :: i = -5
    character(3) :: x(2) = [(repeat("a", i)//repeat("b", 3-i), i = 1, 2)]
end module

program implied_do_initial_value_scope_03
    use implied_do_initial_value_scope_03_m, only: mi => i, mx => x
    implicit none
    integer :: i = -5
    ! `k` is used below, as GFortran rejects the loop if `i` itself is
    integer :: k
    equivalence (i, k)
    character(3) :: x(2) = [(repeat("a", i)//repeat("b", 3-i), i = 1, 2)]
    if (mi /= -5) error stop 1
    if (mx(1) /= "abb" .or. mx(2) /= "aab") error stop 2
    if (k /= -5) error stop 3
    if (x(1) /= "abb" .or. x(2) /= "aab") error stop 4
    print *, "ok"
end program
