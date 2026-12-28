program string_deferred_array_scalar_assign_01
    implicit none

    type :: holder_t
        character(len=:), allocatable :: p(:)
    end type

    character(len=:), allocatable :: p(:)
    character(len=:), allocatable :: q(:,:)
    character(len=:), allocatable :: z(:)
    character(len=10), allocatable :: fixed(:)
    character(len=4) :: s4
    character(len=:), allocatable :: ds
    type(holder_t) :: h
    integer :: calls

    ! 1. Basic reproducer: scalar constant of shorter length
    allocate(character(len=10) :: p(2))
    p = ' '
    if (len(p) /= 1) error stop 1
    if (size(p) /= 2) error stop 2
    if (lbound(p, 1) /= 1 .or. ubound(p, 1) /= 2) error stop 3
    if (p(1) /= ' ' .or. p(2) /= ' ') error stop 4

    ! 2. Non-default lower bounds, longer length
    deallocate(p)
    allocate(character(len=10) :: p(3:5))
    p = 'abc'
    if (len(p) /= 3) error stop 5
    if (size(p) /= 3) error stop 6
    if (lbound(p, 1) /= 3 .or. ubound(p, 1) /= 5) error stop 7
    if (any(p /= 'abc')) error stop 8

    ! 3. Same-length reassignment
    p = 'xyz'
    if (len(p) /= 3) error stop 9
    if (lbound(p, 1) /= 3 .or. ubound(p, 1) /= 5) error stop 10
    if (any(p /= 'xyz')) error stop 11

    ! 4. Zero-length scalar string and back to non-zero length
    p = ''
    if (.not. allocated(p)) error stop 12
    if (len(p) /= 0) error stop 13
    if (size(p) /= 3) error stop 14
    if (lbound(p, 1) /= 3 .or. ubound(p, 1) /= 5) error stop 15
    p = 'hello'
    if (len(p) /= 5) error stop 16
    if (lbound(p, 1) /= 3 .or. ubound(p, 1) /= 5) error stop 17
    if (any(p /= 'hello')) error stop 18

    ! 5. Aliasing scalar RHS: substring, trim, concat, element
    p = 'abcdef'
    p = p(3)(2:4)
    if (len(p) /= 3) error stop 19
    if (lbound(p, 1) /= 3 .or. ubound(p, 1) /= 5) error stop 20
    if (any(p /= 'bcd')) error stop 21

    p = 'hi   '
    p = trim(p(3))
    if (len(p) /= 2) error stop 22
    if (lbound(p, 1) /= 3 .or. ubound(p, 1) /= 5) error stop 23
    if (any(p /= 'hi')) error stop 24

    p = p(3) // '!'
    if (len(p) /= 3) error stop 25
    if (lbound(p, 1) /= 3 .or. ubound(p, 1) /= 5) error stop 26
    if (any(p /= 'hi!')) error stop 27

    p = p(4)
    if (len(p) /= 3) error stop 28
    if (any(p /= 'hi!')) error stop 29

    ! 6. Fixed-length and deferred-length scalar variables (including empty)
    s4 = 'test'
    p = s4
    if (len(p) /= 4) error stop 30
    if (any(p /= 'test')) error stop 31

    ds = 'dynamic'
    p = ds
    if (len(p) /= 7) error stop 32
    if (any(p /= 'dynamic')) error stop 33

    ds = ''
    p = ds
    if (len(p) /= 0) error stop 34
    if (lbound(p, 1) /= 3 .or. ubound(p, 1) /= 5) error stop 35

    ! 7. Function returning scalar string (evaluated once)
    calls = 0
    p = make_str(6)
    if (calls /= 1) error stop 36
    if (len(p) /= 6) error stop 37
    if (lbound(p, 1) /= 3 .or. ubound(p, 1) /= 5) error stop 38
    if (any(p /= '123456')) error stop 39

    ! 8. Array section must NOT reallocate whole array length
    p(3:4) = 'x'
    if (len(p) /= 6) error stop 40
    if (p(3) /= 'x     ' .or. p(4) /= 'x     ' .or. p(5) /= '123456') error stop 41

    ! 9. 2D deferred-length array with non-default lower bounds
    allocate(character(len=10) :: q(-1:1, 2:3))
    q = 'xy'
    if (len(q) /= 2) error stop 42
    if (lbound(q, 1) /= -1 .or. ubound(q, 1) /= 1) error stop 43
    if (lbound(q, 2) /= 2 .or. ubound(q, 2) /= 3) error stop 44
    if (any(q /= 'xy')) error stop 45

    q = ''
    if (len(q) /= 0) error stop 46
    if (size(q, 1) /= 3 .or. size(q, 2) /= 2) error stop 47

    ! 10. Zero-size allocated array
    allocate(character(len=10) :: z(0))
    z = 'ab'
    if (.not. allocated(z)) error stop 48
    if (len(z) /= 2) error stop 49
    if (size(z) /= 0) error stop 50

    ! 11. Derived-type allocatable deferred-length character array component
    allocate(character(len=8) :: h%p(2:4))
    h%p = 'ok'
    if (len(h%p) /= 2) error stop 51
    if (lbound(h%p, 1) /= 2 .or. ubound(h%p, 1) /= 4) error stop 52
    if (any(h%p /= 'ok')) error stop 53

    ! 12. Explicit-length allocatable character array must keep its declared length
    allocate(fixed(2))
    fixed = ' '
    if (len(fixed) /= 10) error stop 54
    if (fixed(1) /= '          ' .or. fixed(2) /= '          ') error stop 55

    print *, "ok"
contains

    function make_str(n) result(res)
        integer, intent(in) :: n
        character(len=n) :: res
        integer :: i
        calls = calls + 1
        do i = 1, n
            res(i:i) = achar(iachar('0') + mod(i, 10))
        end do
    end function

end program
