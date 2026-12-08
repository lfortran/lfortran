! Assumed-size dummy arguments declared only on an ENTRY (not on the host
! procedure), called through explicit interfaces and from a module.

module entry_assumed_size_01_mod
implicit none
contains
    subroutine mod_host(y)
        integer, intent(inout) :: y(*)
        integer :: n, m, a(*), b(n, *), c(2:3, *)
        integer, intent(in) :: d
        dimension d(*)
        y(1) = y(1) + 1
        return
    entry mod_ent1(n, a, b, c)
        a(1) = b(1, 2) + b(n, 1) + c(2, 1) + c(3, 2)
        return
    entry mod_ent2(m, d, a)
        a(1) = d(1) + d(m)
    end subroutine

    integer function mod_fn_host()
        integer :: x(*), mod_fn_ent
        mod_fn_host = 7
        return
    entry mod_fn_ent(x)
        mod_fn_ent = x(1) + x(2)
    end function
end module

integer function entry_assumed_size_01_fn_host()
    implicit none
    integer :: x(*), entry_assumed_size_01_fn_ent
    entry_assumed_size_01_fn_host = 11
    return
entry entry_assumed_size_01_fn_ent(x)
    entry_assumed_size_01_fn_ent = x(1) * 2
end function

subroutine entry_assumed_size_01_sub_host(h)
    implicit none
    integer, intent(inout) :: h(*)
    integer, intent(in) :: n
    integer, intent(inout) :: p(*), q(n, *)
    h(1) = h(1) + 5
    return
entry entry_assumed_size_01_sub_ent(n, p, q)
    p(1) = q(1, 1) + q(n, 2)
end subroutine

program entry_assumed_size_01
    use entry_assumed_size_01_mod
    implicit none
    interface
        integer function entry_assumed_size_01_fn_host()
        end function
        integer function entry_assumed_size_01_fn_ent(x)
            integer :: x(*)
        end function
        subroutine entry_assumed_size_01_sub_host(h)
            integer, intent(inout) :: h(*)
        end subroutine
        subroutine entry_assumed_size_01_sub_ent(n, p, q)
            integer, intent(in) :: n
            integer, intent(inout) :: p(*), q(n, *)
        end subroutine
    end interface

    integer :: v(3), m2(2, 2), m3(2, 2), out1(1), res

    ! External function host and ENTRY with entry-only assumed-size dummy
    if (entry_assumed_size_01_fn_host() /= 11) error stop 1
    v = [21, 5, 9]
    res = entry_assumed_size_01_fn_ent(v)
    if (res /= 42) error stop 2

    ! External subroutine host and ENTRY with 1D and 2D assumed-size dummies
    call entry_assumed_size_01_sub_host(v)
    if (v(1) /= 26) error stop 3
    m2 = reshape([1, 2, 3, 4], [2, 2])
    out1 = 0
    call entry_assumed_size_01_sub_ent(2, out1, m2)
    if (out1(1) /= 5) error stop 4

    ! Module subroutine host and multiple ENTRY points (1D, 2D, non-1 lower
    ! bound, separate DIMENSION statement, shared/unshared assumed-size dummies)
    v = [10, 20, 30]
    call mod_host(v)
    if (v(1) /= 11) error stop 5
    m2 = reshape([1, 2, 3, 4], [2, 2])
    m3 = reshape([10, 20, 30, 40], [2, 2])
    out1 = 0
    call mod_ent1(2, out1, m2, m3)
    ! b(1,2)=3, b(2,1)=2, c(2,1)=10, c(3,2)=40 -> 55
    if (out1(1) /= 55) error stop 6
    out1 = 0
    call mod_ent2(3, v, out1)
    ! d(1)=11, d(3)=30 -> 41
    if (out1(1) /= 41) error stop 7

    ! Module function host and ENTRY
    if (mod_fn_host() /= 7) error stop 8
    if (mod_fn_ent(v) /= 31) error stop 9

    print *, "ok"
end program
