! A dummy argument hides an entity of the host with the same name in the
! whole procedure, also in the array bounds and character lengths before its
! own declaration. The implicit typing rules give its type there.
module host_assoc_30_m
    integer :: n = 2, m = 2
    integer, parameter :: k = 2
    real :: l = 2.5
    integer :: j(4) = 2
contains
    subroutine check_variable(a, n)
        real, intent(in) :: a(n, n)
        character(len=n) :: text
        integer, intent(in) :: n
        real :: work(2*n + m)
        if (size(a) /= 9) error stop 1
        if (len(text) /= 3) error stop 2
        if (size(work) /= 8) error stop 3
    end subroutine

    subroutine check_constant(a, k)
        real, intent(in) :: a(k, k)
        integer, intent(in) :: k
        if (size(a) /= 9) error stop 4
    end subroutine

    subroutine check_other_type(a, l)
        real, intent(in) :: a(l, l)
        integer, intent(in) :: l
        if (size(a) /= 9) error stop 5
    end subroutine

    subroutine check_other_rank(a, text, j)
        real, intent(in) :: a(j, j)
        character(len=j), intent(in) :: text
        integer, intent(in) :: j
        if (size(a) /= 9) error stop 6
        if (len(text) /= 3) error stop 7
    end subroutine

    subroutine check_untyped(a, n)
        real, intent(in) :: a(n, n)
        if (size(a) /= 9) error stop 8
    end subroutine

    ! No local entity of these names: the variables of the host are used
    subroutine check_host(a)
        real, intent(in) :: a(n, *)
        real :: work(n + m + k)
        volatile :: m
        if (size(a, 1) /= 2) error stop 9
        if (size(work) /= 6) error stop 10
    end subroutine

    function doubled(n) result(r)
        real :: r(n)
        integer, intent(in) :: n
        r = 2.0
    end function
end module

program host_assoc_30
    use host_assoc_30_m, only: check_variable, check_constant, &
        check_other_type, check_other_rank, check_untyped, check_host, &
        doubled
    implicit none
    interface
        subroutine host_assoc_30_fill(a, n)
            import
            real, intent(out) :: a(n, n)
            integer, intent(in) :: n
        end subroutine
    end interface
    integer :: n = 2
    real :: w(3, 3)

    w = 0.0
    call host_assoc_30_fill(w, 3)
    if (any(w /= 1.0)) error stop 11
    call check_variable(w, 3)
    call check_constant(w, 3)
    call check_other_type(w, 3)
    call check_other_rank(w, "abc", 3)
    call check_untyped(w, 3)
    call check_host(w)
    if (size(doubled(3)) /= 3) error stop 12
    if (n /= 2) error stop 13
    print *, "ok"
end program

subroutine host_assoc_30_fill(a, n)
    implicit none
    integer, intent(in) :: n
    real, intent(out) :: a(n, n)
    a = 1.0
end subroutine
