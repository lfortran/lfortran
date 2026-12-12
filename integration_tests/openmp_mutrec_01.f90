module openmp_mutrec_01_mod
    implicit none
contains
    recursive subroutine sub_a(n, a)
        integer, intent(in) :: n
        integer, pointer, intent(inout) :: a(:)
        integer :: i
        if (n <= 0) return
        call sub_b(n - 1, a)
        !$omp parallel do default(none) private(i) shared(a)
        do i = 1, size(a)
            a(i) = a(i) + 1
        end do
        !$omp end parallel do
    end subroutine sub_a

    recursive subroutine sub_b(n, a)
        integer, intent(in) :: n
        integer, pointer, intent(inout) :: a(:)
        if (n <= 0) return
        call sub_a(n - 1, a)
    end subroutine sub_b

    recursive subroutine cycle_a(n, b)
        integer, intent(in) :: n
        integer, pointer, intent(inout) :: b(:)
        integer :: i
        if (n <= 0) return
        call cycle_b(n - 1, b)
        !$omp parallel do default(none) private(i) shared(b)
        do i = 1, size(b)
            b(i) = b(i) + 1
        end do
        !$omp end parallel do
    end subroutine cycle_a

    recursive subroutine cycle_b(n, b)
        integer, intent(in) :: n
        integer, pointer, intent(inout) :: b(:)
        if (n <= 0) return
        call cycle_c(n - 1, b)
    end subroutine cycle_b

    recursive subroutine cycle_c(n, b)
        integer, intent(in) :: n
        integer, pointer, intent(inout) :: b(:)
        if (n <= 0) return
        call cycle_a(n - 1, b)
    end subroutine cycle_c

    subroutine leaf_sum(a, s)
        integer, pointer, intent(in) :: a(:)
        integer, intent(out) :: s
        integer :: i
        s = 0
        !$omp parallel do default(none) private(i) shared(a) reduction(+:s)
        do i = 1, size(a)
            s = s + a(i)
        end do
        !$omp end parallel do
    end subroutine leaf_sum

    recursive subroutine swap_a(n, x, y, total)
        integer, intent(in) :: n
        integer, target, intent(in) :: x(4), y(4)
        integer, intent(inout) :: total
        integer :: s
        if (n <= 0) return
        call leaf_sum(x, s)
        total = total + s
        call swap_b(n - 1, y, x, total)
    end subroutine swap_a

    recursive subroutine swap_b(n, p, q, total)
        integer, intent(in) :: n
        integer, target, intent(in) :: p(4), q(4)
        integer, intent(inout) :: total
        if (n <= 0) return
        call swap_a(n - 1, p, q, total)
    end subroutine swap_b

    subroutine mid1(a, s)
        integer, target, intent(in) :: a(4)
        integer, intent(out) :: s
        call leaf_sum(a, s)
    end subroutine mid1

    subroutine mid2(b, s)
        integer, target, intent(in) :: b(4)
        integer, intent(out) :: s
        call leaf_sum(b, s)
    end subroutine mid2

    subroutine diamond_sub(w, s1, s2)
        integer, target, intent(in) :: w(4)
        integer, intent(out) :: s1, s2
        call mid1(w, s1)
        call mid2(w, s2)
    end subroutine diamond_sub
end module openmp_mutrec_01_mod

program openmp_mutrec_01
    use openmp_mutrec_01_mod, only: sub_a, cycle_a, swap_a, mid1, mid2, diamond_sub
    implicit none
    integer, target :: buf1(4), buf2(4), u(4), v(4), dx(4), dy(4), dz(4), dw(4)
    integer, pointer :: a(:), b(:)
    integer :: total, s1, s2, s3, s4, s5, s6

    buf1 = 0
    a => buf1
    call sub_a(3, a)
    if (any(a /= 2)) error stop 1

    buf2 = 0
    b => buf2
    call cycle_a(4, b)
    if (any(b /= 2)) error stop 2

    u = [1, 2, 3, 4]
    v = [10, 20, 30, 40]
    total = 0
    call swap_a(3, u, v, total)
    if (total /= 110) error stop 3

    dx = [1, 2, 3, 4]
    dy = [10, 20, 30, 40]
    call mid1(dx, s1)
    call mid2(dy, s2)
    if (s1 /= 10 .or. s2 /= 100) error stop 4

    dz = [2, 4, 6, 8]
    call mid1(dz, s3)
    call mid2(dz, s4)
    if (s3 /= 20 .or. s4 /= 20) error stop 5

    dw = [3, 6, 9, 12]
    call diamond_sub(dw, s5, s6)
    if (s5 /= 30 .or. s6 /= 30) error stop 6

    print *, a, b, total, s1, s2, s3, s4, s5, s6
end program openmp_mutrec_01
