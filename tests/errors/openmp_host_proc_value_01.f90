module openmp_host_proc_value_01_m
implicit none
abstract interface
    integer function fn_t(x)
        integer, intent(in) :: x
    end function fn_t
end interface
contains
integer function apply(f, x)
    procedure(fn_t) :: f
    integer, intent(in) :: x
    apply = f(x)
end function apply

subroutine outer(base, a)
    integer, intent(in) :: base
    integer, intent(inout) :: a(16)
    integer :: i
    !$omp parallel do num_threads(2) private(i)
    do i = 1, 16
        a(i) = apply(add_base, i)
    end do
    !$omp end parallel do
contains
    integer function add_base(x)
        integer, intent(in) :: x
        add_base = x + base
    end function add_base
end subroutine outer
end module openmp_host_proc_value_01_m
