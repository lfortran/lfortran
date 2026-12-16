! Elemental module function called inside do concurrent (#16128)
module openmp_135_m
    implicit none
contains
    elemental function f(x) result(y)
        real, intent(in) :: x
        real :: y
        y = 2.0 * x
    end function f

    subroutine run(s, p)
        real, intent(in) :: s(:)
        real, intent(out) :: p(:)
        integer :: j
        do concurrent (j = 1:size(p))
            p(j) = f(s(j))
        end do
    end subroutine run
end module openmp_135_m

program openmp_135
    use openmp_135_m, only: run
    implicit none
    real :: s(4) = 1.0, p(4)
    call run(s, p)
    print *, p
    if (any(abs(p - 2.0) > 1e-6)) error stop
end program openmp_135
