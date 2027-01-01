program class_empty_struct_01
    implicit none

    type :: empty_t
    end type empty_t

    type :: holder_t
        type(empty_t), allocatable :: c
    end type holder_t

    class(empty_t), allocatable :: x, y
    class(*), allocatable :: u, v
    class(holder_t), allocatable :: h1, h2
    logical :: matched

    allocate(empty_t :: x)
    if (.not. allocated(x)) error stop 1
    y = x
    if (.not. allocated(y)) error stop 2
    deallocate(x, y)
    if (allocated(x) .or. allocated(y)) error stop 3

    allocate(empty_t :: u)
    if (.not. allocated(u)) error stop 4
    v = u
    if (.not. allocated(v)) error stop 5
    matched = .false.
    select type (v)
    type is (empty_t)
        matched = .true.
    end select
    if (.not. matched) error stop 6
    deallocate(u, v)
    if (allocated(u) .or. allocated(v)) error stop 7

    allocate(holder_t :: h1)
    allocate(h1%c)
    if (.not. allocated(h1%c)) error stop 8
    h2 = h1
    if (.not. allocated(h2)) error stop 9
    if (.not. allocated(h2%c)) error stop 10
    deallocate(h1, h2)
    if (allocated(h1) .or. allocated(h2)) error stop 11

    print *, "ok"
end program class_empty_struct_01
