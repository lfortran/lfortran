! Generic interface sharing the name of its external specific procedure
! with assumed-shape dummies (rank-1, rank-2, function, second specific,
! and keyword call from another module) (#17158).
module generic_name_self_ext_01_m
    implicit none
    interface gnse01_s
        subroutine gnse01_s(n, v)
            integer, intent(inout) :: n
            integer, intent(in) :: v(:)
        end subroutine
        subroutine gnse01_s_r(x, v)
            real, intent(inout) :: x
            real, intent(in) :: v(:)
        end subroutine
    end interface

    interface gnse01_s2
        subroutine gnse01_s2(n, v)
            integer, intent(inout) :: n
            integer, intent(in) :: v(:, :)
        end subroutine
    end interface

    interface gnse01_f
        integer function gnse01_f(v)
            integer, intent(in) :: v(:)
        end function
    end interface
end module

module generic_name_self_ext_01_caller
    use generic_name_self_ext_01_m
    implicit none
contains
    subroutine call_with_keywords(k)
        integer, intent(inout) :: k
        call gnse01_s(v=[4, 5], n=k)
    end subroutine
end module

subroutine gnse01_s(n, v)
    implicit none
    integer, intent(inout) :: n
    integer, intent(in) :: v(:)
    n = n + sum(v)
end subroutine

subroutine gnse01_s_r(x, v)
    implicit none
    real, intent(inout) :: x
    real, intent(in) :: v(:)
    x = x + sum(v)
end subroutine

subroutine gnse01_s2(n, v)
    implicit none
    integer, intent(inout) :: n
    integer, intent(in) :: v(:, :)
    n = n + sum(v)
end subroutine

integer function gnse01_f(v)
    implicit none
    integer, intent(in) :: v(:)
    gnse01_f = sum(v) + size(v)
end function

program generic_name_self_ext_01
    use generic_name_self_ext_01_m
    use generic_name_self_ext_01_caller
    implicit none
    integer :: n, a(2, 2)
    real :: x

    n = 1
    call gnse01_s(n, [2, 3])
    if (n /= 6) error stop 1

    x = 1.5
    call gnse01_s(x, [2.0, 3.5])
    if (abs(x - 7.0) > 1e-6) error stop 2

    a = reshape([1, 2, 3, 4], [2, 2])
    n = 1
    call gnse01_s2(n, a)
    if (n /= 11) error stop 3

    if (gnse01_f([10, 20, 30]) /= 63) error stop 4

    n = 2
    call call_with_keywords(n)
    if (n /= 11) error stop 5

    print *, "ok"
end program
