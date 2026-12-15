! Final subroutines selected by kind type parameter and rank only, never by
! the len parameter: a scalar and a rank-1 final for one kind, an elemental
! final for another kind, and no final called for a rank-2 object of the
! first kind; locals with run-time lens are finalized at subprogram end
! (7.5.6.2, C793, C.3.6).
module pdt_len_67_m
    implicit none
    type :: t(k, n)
        integer, kind :: k
        integer, len :: n
        real(k) :: v(n)
    contains
        final :: fin_s4, fin_v4, fin_e8
    end type
    integer :: n_s4 = 0, n_v4 = 0, n_e8 = 0, last_size = -1, sum_len = 0
contains
    integer function rt(n)
        integer, intent(in) :: n
        rt = n + command_argument_count()
    end function
    subroutine fin_s4(x)
        type(t(4, *)), intent(inout) :: x
        n_s4 = n_s4 + 1
        sum_len = sum_len + x%n
    end subroutine
    subroutine fin_v4(x)
        type(t(4, *)), intent(inout) :: x(:)
        n_v4 = n_v4 + 1
        last_size = size(x)
        sum_len = sum_len + x%n
    end subroutine
    impure elemental subroutine fin_e8(x)
        type(t(8, *)), intent(inout) :: x
        n_e8 = n_e8 + 1
        sum_len = sum_len + x%n
    end subroutine
    subroutine example(m)
        integer, intent(in) :: m
        type(t(4, m)) :: a, b(10), c(m, 2)
        type(t(8, m + 1)) :: d(m, m)
        a%v = 1
        b(1)%v = 2
        c(1, 1)%v = 3
        d(1, 1)%v = 4
    end subroutine
end module

program pdt_len_67
    use pdt_len_67_m
    implicit none
    integer :: m

    m = rt(3)
    call example(m)
    if (n_s4 /= 1) error stop "scalar kind-4 final"
    if (n_v4 /= 1 .or. last_size /= 10) error stop "rank-1 kind-4 final"
    if (n_e8 /= m*m) error stop "elemental kind-8 final"
    if (sum_len /= m + m + m*m*(m + 1)) error stop "len seen by finals"

    n_s4 = 0; n_v4 = 0; n_e8 = 0; sum_len = 0
    block
        type(t(8, 2)) :: e(3)
        type(t(4, 5)) :: f
        e(1)%v = 0
        f%v = 0
    end block
    if (n_e8 /= 3 .or. n_s4 /= 1 .or. n_v4 /= 0) error stop "block finals"
    if (sum_len /= 3*2 + 5) error stop "block len sum"
    print *, "ok"
end program
