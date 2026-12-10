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

    subroutine mod_char_host(k)
        integer, intent(inout) :: k
        integer, intent(in) :: n
        character(len=*) :: sstar(*), sa(:)
        character(len=n) :: sn(*), sna(:)
        k = k + 1
        return
    entry mod_char_asssize(sstar, n, sn)
        if (sstar(1) /= "hello") error stop 21
        if (sstar(2) /= "world") error stop 22
        if (sn(1) /= "hi") error stop 23
        if (sn(2) /= "pq") error stop 24
        return
    entry mod_char_ashape(sa, n, sna)
        if (sa(1) /= "hello") error stop 25
        if (sa(2) /= "world") error stop 26
        if (sna(1) /= "hi") error stop 27
        if (sna(2) /= "pq") error stop 28
    end subroutine

    subroutine mod_desc_host(k)
        integer, intent(inout) :: k
        integer :: ia(:)
        integer, allocatable :: ia_alloc(:)
        integer, pointer :: ia_ptr(:)
        k = k + 1
        return
    entry mod_desc_ent(ia, ia_alloc, ia_ptr)
        if (ia(1) + ia(2) /= 30) error stop 29
        if (.not. allocated(ia_alloc)) error stop 30
        if (ia_alloc(1) /= 40) error stop 31
        if (.not. associated(ia_ptr)) error stop 32
        if (ia_ptr(1) /= 50) error stop 33
    end subroutine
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

    integer :: v(3), m2(2, 2), m3(2, 2), out1(1), res, k
    integer, allocatable :: v_alloc(:)
    integer, target :: v_tgt(2)
    integer, pointer :: v_ptr(:)
    character(len=5) :: c5(2)
    character(len=2) :: c2(2)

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

    ! ENTRY-only character arrays (assumed-size & assumed-shape, * & len=n)
    k = 0
    call mod_char_host(k)
    if (k /= 1) error stop 10
    c5 = ["hello", "world"]
    c2 = ["hi", "pq"]
    call mod_char_asssize(c5, 2, c2)
    call mod_char_ashape(c5, 2, c2)

    ! ENTRY-only descriptor arrays (assumed-shape, allocatable, pointer)
    call mod_desc_host(k)
    if (k /= 2) error stop 11
    allocate(v_alloc(2))
    v_alloc = [40, 41]
    v_tgt = [50, 51]
    v_ptr => v_tgt
    call mod_desc_ent([10, 20], v_alloc, v_ptr)

    print *, "ok"
end program
