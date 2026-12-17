program coarrays_90
    use iso_fortran_env, only: atomic_int_kind
    implicit none
    integer(atomic_int_kind) :: a[*], v, w
    integer :: me, ni, prev, s
    me = this_image()
    ni = num_images()
    prev = me - 1
    if (prev < 1) prev = ni
    a = 0
    sync all

    ! every image defines the value of the next image
    call atomic_define(a[mod(me, ni) + 1], int(me, atomic_int_kind))
    sync all
    call atomic_ref(v, a[me])
    if (v /= prev) error stop "atomic_ref after atomic_define"

    ! a value of another integer kind is converted, and stat is optional
    s = -1
    call atomic_define(a[me], 7, s)
    if (s /= 0) error stop "atomic_define stat"
    s = -1
    call atomic_ref(w, a[me], s)
    if (s /= 0) error stop "atomic_ref stat"
    if (w /= 7) error stop "atomic_define of a default integer"
    sync all
    if (me == 1) print *, "ok"
end program
