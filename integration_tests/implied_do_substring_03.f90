! Substrings whose bounds, and so the expression of their length, depend on
! the variable of the implied do loop, as operands of a concatenation
program implied_do_substring_03
    implicit none
    character(4), parameter :: c = "abcd"
    character(3), parameter :: a(3) = ["ab ", " de", "ghi"]
    integer :: i
    character(3), parameter :: p1(2) = [(a(1)(i:i)//"zz", i = 1, 2)]
    character(3), parameter :: p2(2) = [(c(i:i+1)//"z", i = 1, 2)]
    character(4), parameter :: p3(3) = [(c(1:i)//c(i+1:4), i = 1, 3)]
    character(3) :: x1(2) = [(a(1)(i:i)//"zz", i = 1, 2)]
    character(3) :: x2(2) = [(c(i:i+1)//"z", i = 1, 2)]
    character(4) :: x3(3) = [(c(1:i)//c(i+1:4), i = 1, 3)]
    character(5) :: x4(2) = [("<"//a(i)(i:i+1)//">"//c(i:i), i = 1, 2)]
    if (any(p1 /= ["azz", "bzz"]) .or. any(x1 /= ["azz", "bzz"])) error stop 1
    if (any(p2 /= ["abz", "bcz"]) .or. any(x2 /= ["abz", "bcz"])) error stop 2
    if (any(p3 /= "abcd") .or. any(x3 /= "abcd")) error stop 3
    if (any(x4 /= ["<ab>a", "<de>b"])) error stop 4
    call check()
    print *, "ok"
contains
    subroutine check()
        integer :: j
        character(3) :: y1(2) = [(a(1)(j:j)//"zz", j = 1, 2)]
        character(4) :: y3(3) = [(c(1:j)//c(j+1:4), j = 1, 3)]
        if (any(y1 /= ["azz", "bzz"])) error stop 5
        if (any(y3 /= "abcd")) error stop 6
    end subroutine
end program
