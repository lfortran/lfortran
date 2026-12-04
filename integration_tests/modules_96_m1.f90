module modules_96_m1
    implicit none
contains
    function greet(s) result(r)
        character(len=*), intent(in) :: s
        character(len=:), allocatable :: r
        r = "Hello, " // trim(s) // "!"
    end function

    function shout(s) result(r)
        character(len=*), intent(in) :: s
        character(len=:), allocatable :: r
        r = trim(adjustl(s)) // "!!"
    end function

    integer function count_nonblank(s) result(n)
        character(len=*), intent(in) :: s
        n = len_trim(s) - (len_trim(s) - len(trim(s)))
    end function

    real function trace_of_square(a) result(t)
        real, intent(in) :: a(:, :)
        real :: b(size(a, 1), size(a, 2))
        integer :: i
        b = matmul(a, a)
        t = 0
        do i = 1, size(b, 1)
            t = t + b(i, i)
        end do
    end function
end module
