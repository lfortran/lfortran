program string_deferred_assign_01
    implicit none

    type :: holder_t
        character(len=:), allocatable :: label
    end type holder_t

    character(len=:), allocatable :: s, t, u
    type(holder_t) :: h
    integer :: i, ck, expected_ck

    ! 1. Initially unallocated -> allocated
    if (allocated(t)) error stop 1
    s = '0123456789abcdef'
    t = s
    if (.not. allocated(t)) error stop 2
    if (len(t) /= 16) error stop 3
    if (t /= '0123456789abcdef') error stop 4

    ! 2. Same-length repeated assignment in a loop
    ck = 0
    expected_ck = 0
    do i = 1, 1000
        s(1:1) = achar(32 + mod(i, 95))
        t = s
        if (len(t) /= 16) error stop 5
        ck = ck + iachar(t(1:1))
        expected_ck = expected_ck + (32 + mod(i, 95))
    end do
    if (ck /= expected_ck) error stop 6
    if (t(2:16) /= '123456789abcdef') error stop 7

    ! 3. Grow and shrink
    t = 'abcd'
    if (len(t) /= 4 .or. t /= 'abcd') error stop 8
    t = 'wxyz'
    if (len(t) /= 4 .or. t /= 'wxyz') error stop 9
    t = '0123456789abcdef0123456789abcdef'
    if (len(t) /= 32 .or. t /= '0123456789abcdef0123456789abcdef') error stop 10
    t = 'hi'
    if (len(t) /= 2 .or. t /= 'hi') error stop 11

    ! 4. Zero-length assignments (unallocated -> "", "" -> "", non-empty -> "", "" -> non-empty)
    if (allocated(u)) error stop 12
    u = ''
    if (.not. allocated(u)) error stop 13
    if (len(u) /= 0) error stop 14
    u = ''
    if (.not. allocated(u)) error stop 15
    if (len(u) /= 0) error stop 16
    u = 'abc'
    if (len(u) /= 3 .or. u /= 'abc') error stop 17
    u = ''
    if (.not. allocated(u)) error stop 18
    if (len(u) /= 0) error stop 19

    ! 5. Self-assignment (non-empty and zero-length)
    t = 'abcdefghij'
    t = t
    if (len(t) /= 10 .or. t /= 'abcdefghij') error stop 20
    u = u
    if (.not. allocated(u) .or. len(u) /= 0) error stop 21

    ! 6. Overlapping substring assignments + subsequent same-length and grow
    t = '0123456789'
    t = t(2:8)
    if (len(t) /= 7 .or. t /= '1234567') error stop 22
    t = 'abcdefg'
    if (len(t) /= 7 .or. t /= 'abcdefg') error stop 23
    t = t(1:5)
    if (len(t) /= 5 .or. t /= 'abcde') error stop 24
    t = t(1:len(t))
    if (len(t) /= 5 .or. t /= 'abcde') error stop 25
    t = '0123456789abcdef'
    if (len(t) /= 16 .or. t /= '0123456789abcdef') error stop 26

    ! 7. Derived-type deferred-length allocatable component
    if (allocated(h%label)) error stop 27
    h%label = 'alpha'
    if (.not. allocated(h%label) .or. len(h%label) /= 5 .or. h%label /= 'alpha') error stop 28
    do i = 1, 20
        h%label = 'beta!'
        if (len(h%label) /= 5 .or. h%label /= 'beta!') error stop 29
    end do
    h%label = 'longer_label_value'
    if (len(h%label) /= 18 .or. h%label /= 'longer_label_value') error stop 30
    h%label = h%label(8:12)
    if (len(h%label) /= 5 .or. h%label /= 'label') error stop 31
    h%label = ''
    if (.not. allocated(h%label) .or. len(h%label) /= 0) error stop 32

    ! 8. Dummy argument deferred-length allocatable
    deallocate(t)
    call assign_dummy(t, 'first')
    if (.not. allocated(t) .or. len(t) /= 5 .or. t /= 'first') error stop 33
    call assign_dummy(t, 'secnd')
    if (len(t) /= 5 .or. t /= 'secnd') error stop 34
    call assign_dummy(t, 'much_longer_string')
    if (len(t) /= 18 .or. t /= 'much_longer_string') error stop 35
    call assign_dummy(t, '')
    if (.not. allocated(t) .or. len(t) /= 0) error stop 36

    print *, 'ok'

contains

    subroutine assign_dummy(dst, src)
        character(len=:), allocatable, intent(inout) :: dst
        character(len=*), intent(in) :: src
        dst = src
    end subroutine assign_dummy

end program string_deferred_assign_01
