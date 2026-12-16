module modules_100_m2
    ! Uses the bind(c) procedures of modules_100_m1, whose object file already
    ! holds the code of the intrinsics their bodies call.
    use modules_100_m1, only: count_nonblank, copy_bits
    implicit none
contains
    integer function twice(n)
        integer, intent(in) :: n
        twice = 2*count_nonblank(n)
    end function

    integer function shifted(n)
        integer, intent(in) :: n
        integer :: to
        to = 0
        call copy_bits(n, to)
        shifted = to
    end function
end module
