program coarray_allocate_01
    implicit none
    integer, allocatable :: a[:]
    integer, allocatable, save :: b(:)[:]    
    integer, allocatable :: x[:, :]
    integer :: stat
    character(len=100) :: errmsg
    integer :: ref(10)
    integer, allocatable :: c(:)[:], d(:)[:]
    integer, allocatable :: e[:], g[:]
    integer :: s
    integer, allocatable :: n[:], o[:], p(:)[:], q(:)[:]
    allocate(a[*], b(10)[*], x[2, *], stat=stat, errmsg=errmsg)
    a = this_image()
    x = this_image()
    deallocate(a, b, x, stat=stat, errmsg=errmsg)
    ! SOURCE= with and without STAT=
    ref = 7
    allocate(c(10)[*], source=ref, stat=stat, errmsg=errmsg)
    allocate(d(10)[*], source=ref)
    deallocate(c, d, stat=stat, errmsg=errmsg)
    ! SOURCE= for scalar coarrays
    allocate(e[*], source=3, stat=stat, errmsg=errmsg)
    allocate(g[*], source=4)
    deallocate(e, g, stat=stat, errmsg=errmsg)
    ! several scalar and array coarrays with SOURCE= and STAT= in one ALLOCATE
    allocate(n[*], p(10)[*], o[*], q(10)[*], source=42, stat=s)
    deallocate(n, p, o, q, stat=s)
end program
