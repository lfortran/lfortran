module arrays_145_spec
    use arrays_145_defs, only: n, m
    implicit none
contains

    subroutine evaluate(x, y)
        real(8), intent(in) :: x(n)
        real(8), intent(out) :: y(m, n)
        integer :: i
        do i = 1, m
            y(i, :) = i*x
        end do
    end subroutine evaluate

    function ones() result(r)
        use arrays_145_defs, only: length
        real(8) :: r(length)
        r = 1
    end function ones

    function twos() result(r)
        use arrays_145_other_defs, only: length
        real(8) :: r(length)
        r = 2
    end function twos

end module arrays_145_spec
