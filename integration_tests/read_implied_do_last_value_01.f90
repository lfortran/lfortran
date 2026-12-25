program read_implied_do_last_value_01
    ! When several implied-do loops in one READ share a loop variable, the
    ! variable keeps the final value of the last loop (#21561), including
    ! when the READ also contains array sections, derived types, pointers,
    ! or allocatable scalars.
    implicit none

    type :: pair_t
        integer :: a
        integer :: b
    end type

    type :: slot_t
        integer, pointer :: p => null()
    end type

    type :: alloc_slot_t
        integer, allocatable :: val
    end type

    integer :: i, j, n, lu
    integer :: a(4), b(4), two(2), many(7), grid(3, 3)
    character(len=4) :: codes(2)
    character(len=64) :: line, s
    type(pair_t) :: pts(4)
    type(slot_t) :: slots(4)
    type(alloc_slot_t) :: aslots(4)

    ! Exact reproducer from #21561 (list-directed internal READ)
    n = 3
    i = 0
    a = 0
    s = '1 2 3'
    read(s, *) (a(i), i=1, 2), (a(i), i=n, 3)
    if (i /= 4) error stop 1
    if (any(a(1:3) /= [1, 2, 3])) error stop 2

    ! Formatted internal READ with shared loop variable
    n = 3
    i = 0
    a = 0
    s = ' 1 2 3'
    read(s, '(3i2)') (a(i), i=1, 2), (a(i), i=n, 3)
    if (i /= 4) error stop 3
    if (any(a(1:3) /= [1, 2, 3])) error stop 4

    ! Array section outside the loops (previously bypassed by can_read_unexpanded)
    n = 3
    i = 0
    a = 0
    b = 0
    s = '10 20 1 2 3'
    read(s, *) b(1:2), (a(i), i=1, 2), (a(i), i=n, 3)
    if (i /= 4) error stop 5
    if (any(b(1:2) /= [10, 20])) error stop 6
    if (any(a(1:3) /= [1, 2, 3])) error stop 7

    ! Formatted READ with array section outside the loops
    n = 3
    i = 0
    a = 0
    b = 0
    s = '1020 1 2 3'
    read(s, '(5i2)') b(1:2), (a(i), i=1, 2), (a(i), i=n, 3)
    if (i /= 4) error stop 8
    if (any(b(1:2) /= [10, 20])) error stop 9
    if (any(a(1:3) /= [1, 2, 3])) error stop 10

    ! Derived type inside the loops (list-directed & formatted)
    n = 3
    i = 0
    s = '1 2 3 4 5 6'
    read(s, *) (pts(i), i=1, 2), (pts(i), i=n, 3)
    if (i /= 4) error stop 11
    if (pts(1)%a /= 1 .or. pts(1)%b /= 2 .or. pts(2)%a /= 3 .or. pts(2)%b /= 4 &
        .or. pts(3)%a /= 5 .or. pts(3)%b /= 6) error stop 12

    n = 3
    i = 0
    s = ' 1 2 3 4 5 6'
    read(s, '(6i2)') (pts(i), i=1, 2), (pts(i), i=n, 3)
    if (i /= 4) error stop 13
    if (pts(3)%a /= 5 .or. pts(3)%b /= 6) error stop 14

    ! Pointer component inside the loops (list-directed & formatted)
    do j = 1, 4
        allocate(slots(j)%p)
        slots(j)%p = 0
        allocate(aslots(j)%val)
        aslots(j)%val = 0
    end do
    n = 3
    i = 0
    s = '11 22 33'
    read(s, *) (slots(i)%p, i=1, 2), (slots(i)%p, i=n, 3)
    if (i /= 4) error stop 15
    if (slots(1)%p /= 11 .or. slots(2)%p /= 22 .or. slots(3)%p /= 33) error stop 16

    n = 3
    i = 0
    s = '112233'
    read(s, '(3i2)') (slots(i)%p, i=1, 2), (slots(i)%p, i=n, 3)
    if (i /= 4) error stop 17
    if (slots(1)%p /= 11 .or. slots(2)%p /= 22 .or. slots(3)%p /= 33) error stop 18

    ! Allocatable scalar component inside the loops (list-directed & formatted)
    n = 3
    i = 0
    s = '41 42 43'
    read(s, *) (aslots(i)%val, i=1, 2), (aslots(i)%val, i=n, 3)
    if (i /= 4) error stop 19
    if (aslots(1)%val /= 41 .or. aslots(2)%val /= 42 .or. aslots(3)%val /= 43) error stop 20

    n = 3
    i = 0
    s = '414243'
    read(s, '(3i2)') (aslots(i)%val, i=1, 2), (aslots(i)%val, i=n, 3)
    if (i /= 4) error stop 21
    if (aslots(1)%val /= 41 .or. aslots(2)%val /= 42 .or. aslots(3)%val /= 43) error stop 22

    ! Nested loops and substrings
    line = '4 8 12 16 20 24 28 32 36'
    n = 7
    codes = '....'
    many = 0
    read(line, '(2a2, 7i3)') (codes(i)(2:3), i=1, 2), (many(i), i=1, n)
    if (i /= 8 .or. any(many(1:7) /= [12, 16, 20, 24, 28, 32, 36])) error stop 23
    if (any(codes /= ['.4 .', '.8 .'])) error stop 24

    grid = 0
    read(line, *) (two(j), j=1, 2), ((grid(j, i), j=1, 3), i=2, n - 4)
    if (i /= 4 .or. j /= 4) error stop 25
    if (any(grid(:, 2:3) /= reshape([12, 16, 20, 24, 28, 32], [3, 2]))) error stop 26

    ! A last loop with zero iterations
    read(line, *) (two(i), i=1, 2), (many(i), i=n, 5)
    if (i /= 7) error stop 27

    ! Unformatted READ with shared variable and negative-stride section in loop
    open(newunit=lu, status='scratch', form='unformatted')
    write(lu) [3, 6, 9, 12, 15, 18, 21, 24, 27]
    rewind(lu)
    read(lu) (two(i), i=2, 1, -1), (many(i), i=1, n)
    if (i /= 8) error stop 28
    if (any(two /= [6, 3]) .or. any(many(1:7) /= [9, 12, 15, 18, 21, 24, 27])) error stop 29

    grid = 0
    rewind(lu)
    read(lu) (grid(3:1:-2, i), i=1, 2), (many(i), i=1, n - 2)
    if (i /= 6) error stop 30
    if (any(grid(:, 1:2) /= reshape([6, 0, 3, 12, 0, 9], [3, 2]))) error stop 31
    if (any(many(1:5) /= [15, 18, 21, 24, 27])) error stop 32
    close(lu)

    do j = 1, 4
        deallocate(slots(j)%p)
        deallocate(aslots(j)%val)
    end do

    print *, 'ok'
end program
