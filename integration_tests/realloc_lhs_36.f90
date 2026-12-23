program realloc_lhs_36
    implicit none

    type :: t
        character(len=:), allocatable :: output(:)
        character(len=5), allocatable :: fixed(:)
        character(len=:), allocatable :: mat(:,:)
    end type

    type(t), allocatable :: param(:)
    character(len=:), allocatable :: arr(:)
    character(len=:), allocatable :: arr2(:,:)

    allocate(param(2))

    ! 1. Unallocated deferred-length character array component via associate
    arr = ['abc', 'def']
    associate(prm => param(1))
        prm%output = arr
        if (.not. allocated(prm%output)) error stop 1
        if (size(prm%output) /= 2) error stop 2
        if (len(prm%output) /= 3) error stop 3
        if (prm%output(1) /= 'abc' .or. prm%output(2) /= 'def') error stop 4

        ! Same shape, same length
        prm%output = ['xyz', 'uvw']
        if (size(prm%output) /= 2 .or. len(prm%output) /= 3) error stop 5
        if (prm%output(1) /= 'xyz' .or. prm%output(2) /= 'uvw') error stop 6

        ! Same shape, different length (longer)
        prm%output = ['hello', 'world']
        if (size(prm%output) /= 2 .or. len(prm%output) /= 5) error stop 7
        if (prm%output(1) /= 'hello' .or. prm%output(2) /= 'world') error stop 8

        ! Same shape, different length (shorter)
        prm%output = ['a', 'b']
        if (size(prm%output) /= 2 .or. len(prm%output) /= 1) error stop 9
        if (prm%output(1) /= 'a' .or. prm%output(2) /= 'b') error stop 10

        ! Different shape, same length
        prm%output = ['p', 'q', 'r']
        if (size(prm%output) /= 3 .or. len(prm%output) /= 1) error stop 11
        if (prm%output(1) /= 'p' .or. prm%output(2) /= 'q' .or. prm%output(3) /= 'r') error stop 12

        ! Different shape, different length
        prm%output = ['four']
        if (size(prm%output) /= 1 .or. len(prm%output) /= 4) error stop 13
        if (prm%output(1) /= 'four') error stop 14

        ! Fixed-length allocatable character array component: unallocated -> same -> different shape
        prm%fixed = ['one  ', 'two  ']
        if (size(prm%fixed) /= 2 .or. len(prm%fixed) /= 5) error stop 15
        if (prm%fixed(1) /= 'one  ' .or. prm%fixed(2) /= 'two  ') error stop 16

        prm%fixed = ['three', 'four ']
        if (size(prm%fixed) /= 2 .or. len(prm%fixed) /= 5) error stop 17
        if (prm%fixed(1) /= 'three' .or. prm%fixed(2) /= 'four ') error stop 18

        prm%fixed = ['alpha', 'beta ', 'gamma']
        if (size(prm%fixed) /= 3 .or. len(prm%fixed) /= 5) error stop 19
        if (prm%fixed(1) /= 'alpha' .or. prm%fixed(2) /= 'beta ' .or. prm%fixed(3) /= 'gamma') error stop 20
    end associate

    ! 2. Direct struct array component access without associate (1D and 2D)
    param(2)%output = arr
    if (.not. allocated(param(2)%output)) error stop 21
    if (size(param(2)%output) /= 2 .or. len(param(2)%output) /= 3) error stop 22
    if (param(2)%output(1) /= 'abc' .or. param(2)%output(2) /= 'def') error stop 23

    param(2)%output = ['longer', 'string', 'values']
    if (size(param(2)%output) /= 3 .or. len(param(2)%output) /= 6) error stop 24
    if (param(2)%output(1) /= 'longer' .or. param(2)%output(3) /= 'values') error stop 25

    arr2 = reshape(['ab', 'cd', 'ef', 'gh'], [2, 2])
    param(2)%mat = arr2
    if (.not. allocated(param(2)%mat)) error stop 26
    if (size(param(2)%mat, 1) /= 2 .or. size(param(2)%mat, 2) /= 2) error stop 27
    if (len(param(2)%mat) /= 2) error stop 28
    if (param(2)%mat(1, 1) /= 'ab' .or. param(2)%mat(2, 2) /= 'gh') error stop 29

    param(2)%mat = reshape(['123', '456', '789', '012', '345', '678'], [3, 2])
    if (size(param(2)%mat, 1) /= 3 .or. size(param(2)%mat, 2) /= 2) error stop 30
    if (len(param(2)%mat) /= 3) error stop 31
    if (param(2)%mat(1, 1) /= '123' .or. param(2)%mat(3, 2) /= '678') error stop 32

    print *, "ok"
end program
