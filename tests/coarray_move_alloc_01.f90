program coarray_move_alloc_01
    implicit none
    integer, allocatable :: a(:)[:], b(:)[:]
    integer :: st
    character(len=64) :: msg
    allocate(a(3)[*])
    call move_alloc(a, b)
    call move_alloc(b, a, stat=st, errmsg=msg)
    deallocate(a)
end program
