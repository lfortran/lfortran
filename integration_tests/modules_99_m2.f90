module modules_99_m2
    ! Uses modules_99_m1 without calling its procedures, so its object holds
    ! none of the intrinsics or helpers their declarations need (#19708).
    use modules_99_m1
    implicit none
contains
    integer function twice(n)
        integer, intent(in) :: n
        twice = 2*n
    end function
end module
