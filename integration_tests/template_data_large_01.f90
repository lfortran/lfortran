! A large DATA array of a template procedure: every instance has an array of its
! own, with the initial value of the DATA statement.
module template_data_large_01_m
    implicit none
contains
    template function counter {t} (x) result(r)
        deferred type :: t
        type(t), intent(in) :: x
        integer :: r
        integer :: a(400000)
        data a(400000) /3/
        r = a(400000)
        a(400000) = a(400000) + 1
    end function

    integer function count_integer() result(r)
        r = counter {integer} (1)
    end function

    integer function count_real() result(r)
        r = counter {real} (1.0)
    end function
end module

program template_data_large_01
    use template_data_large_01_m
    implicit none
    if (count_integer() /= 3) error stop 1
    if (count_real() /= 3) error stop 2
    if (count_integer() /= 4) error stop 3
    if (count_real() /= 4) error stop 4
end program
