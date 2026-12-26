! Attribute statements that name dummy arguments without a type declaration
module attribute_stmt_02_mod
    integer :: k3 = 9
contains
    subroutine s(n, k, x, k3)
        optional k, x, k3
        intent(out) n
        target x
        volatile k3
        n = 0
        if (present(k)) n = n + k
        if (present(x)) n = n + int(2*x)
        if (present(k3)) n = n + k3
    end subroutine

    subroutine a(n, ka, kp)
        allocatable ka(:)
        pointer kp
        optional kp
        n = 0
        if (allocated(ka)) n = size(ka)
        if (present(kp)) n = n + kp
    end subroutine
end module

program attribute_stmt_02
    use attribute_stmt_02_mod, only: s, a
    integer, allocatable :: ia(:)
    integer, pointer :: ip
    call s(n)
    if (n /= 0) error stop
    call s(n, 4)
    if (n /= 4) error stop
    call s(n, x=2.5)
    if (n /= 5) error stop
    call s(n, 1, 2.5, 100)
    if (n /= 106) error stop
    allocate(ia(3), ip)
    ip = 10
    call a(n, ia)
    if (n /= 3) error stop
    call a(n, ia, ip)
    if (n /= 13) error stop
    deallocate(ip)
end program
