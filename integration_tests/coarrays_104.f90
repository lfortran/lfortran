program coarrays_104
    use iso_fortran_env, only: atomic_int_kind
    implicit none
    integer(atomic_int_kind) :: a[*], b[*], c[*], d[*], e[*], f[*], g[*], h[*]
    integer(atomic_int_kind) :: v, old, full
    integer :: me, np, st

    me = this_image()
    np = num_images()
    full = 2_8**np - 1_8
    call atomic_define(a[me], 0)
    call atomic_define(b[me], 0)
    call atomic_define(c[me], 0)
    call atomic_define(d[me], full)
    call atomic_define(e[me], 0)
    call atomic_define(f[me], 0)
    call atomic_define(g[me], full)
    call atomic_define(h[me], 0)
    sync all

    call atomic_add(a[1], me)
    call atomic_fetch_add(b[1], 1, old, st)
    if (st /= 0) error stop 1
    if (old < 0 .or. old >= np) error stop 2
    call atomic_or(c[1], 2_8**(me-1))
    call atomic_and(d[1], -1_8 - 2_8**(me-1), stat=st)
    if (st /= 0) error stop 3
    call atomic_xor(e[1], 2_8**(me-1))
    call atomic_fetch_or(f[1], 2_8**(me-1), old)
    call atomic_fetch_and(g[1], -1_8 - 2_8**(me-1), old)
    call atomic_fetch_xor(h[1], 2_8**(me-1), old, st)
    if (st /= 0) error stop 4
    sync all

    call atomic_ref(v, a[1])
    if (v /= int(np, 8) * int(np + 1, 8) / 2_8) error stop 5
    call atomic_ref(v, b[1])
    if (v /= int(np, 8)) error stop 6
    call atomic_ref(v, c[1])
    if (v /= full) error stop 7
    call atomic_ref(v, d[1])
    if (v /= 0) error stop 8
    call atomic_ref(v, e[1])
    if (v /= full) error stop 9
    call atomic_ref(v, f[1])
    if (v /= full) error stop 10
    call atomic_ref(v, g[1])
    if (v /= 0) error stop 11
    call atomic_ref(v, h[1])
    if (v /= full) error stop 12
    if (me == 1) print *, "ok"
end program coarrays_104
