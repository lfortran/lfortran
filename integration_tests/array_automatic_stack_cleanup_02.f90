! Arrays of characters with --stack-arrays: temporaries and automatic arrays
program array_automatic_stack_cleanup_02
    implicit none
    character(2) :: c(3)
    integer :: i
    c = ["ab", "cd", "ef"]
    do i = 1, 3
        call check((c), 6)
        call check(c // "x", 9)
        call check(c([1, 2, 3]), 6)
        call automatic(i, 2*i)
    end do
    c = c(3:1:-1)
    if (any(c /= ["ef", "cd", "ab"])) error stop 1
contains
    subroutine check(u, n)
        character(*), intent(in) :: u(:)
        integer, intent(in) :: n
        if (size(u) /= 3 .or. len(u)*size(u) /= n) error stop 2
        if (u(1)(1:2) /= "ab" .or. u(3)(1:2) /= "ef") error stop 3
    end subroutine
    subroutine automatic(m, n)
        integer, intent(in) :: m, n
        character(n) :: a(m)
        a = "xyzxyz"
        if (any(a /= "xyzxyz"(1:n))) error stop 4
    end subroutine
end program
