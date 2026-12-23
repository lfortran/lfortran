! The entities of arrays_145_spec_a.f90 with the same interface but other
! bodies, in another order, and more entities and more arrays with bounds from
! a module
module arrays_145_spec
    use arrays_145_defs, only: n, m
    implicit none
    real(8), save :: scale = 1.0d0
contains

    function twos() result(r)
        use arrays_145_other_defs, only: length
        real(8) :: r(length)
        r = 2
    end function twos

    function ones() result(r)
        use arrays_145_defs, only: length
        real(8) :: r(length)
        r = 1
    end function ones

    subroutine helper(a, b, c)
        real(8), intent(in) :: a(n), b(m)
        real(8), intent(out) :: c(m, n)
        integer :: i, j
        do j = 1, n
            do i = 1, m
                c(i, j) = a(j) + b(i)
            end do
        end do
    end subroutine helper

    subroutine evaluate(x, y)
        real(8), intent(in) :: x(n)
        real(8), intent(out) :: y(m, n)
        real(8) :: t(m), unused(n + m)
        t = scale
        unused = 0
        call helper(x, t, y)
        y = y + sum(unused)
    end subroutine evaluate

end module arrays_145_spec
