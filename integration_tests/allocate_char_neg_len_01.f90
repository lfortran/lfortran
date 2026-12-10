program allocate_char_neg_len_01
    implicit none
    integer :: n, calls
    integer(8) :: n8
    character(len=:), allocatable :: s, s1, s2
    character(len=:), allocatable :: a(:)

    ! Runtime negative variable (len=n)
    n = -2
    allocate(character(len=n) :: s)
    if (.not. allocated(s)) error stop 1
    if (len(s) /= 0) error stop 2
    if (s /= "") error stop 3
    deallocate(s)

    ! Positional character(n) syntax with negative variable
    allocate(character(n) :: s)
    if (.not. allocated(s)) error stop 4
    if (len(s) /= 0) error stop 5
    deallocate(s)

    ! Runtime zero and positive values
    n = 0
    allocate(character(len=n) :: s)
    if (len(s) /= 0) error stop 6
    deallocate(s)

    n = 5
    allocate(character(len=n) :: s)
    if (len(s) /= 5) error stop 7
    s = "hello"
    if (s /= "hello") error stop 8
    deallocate(s)

    ! Compile-time constant negative length
    allocate(character(len=-3) :: s)
    if (.not. allocated(s)) error stop 9
    if (len(s) /= 0) error stop 10
    deallocate(s)

    ! Runtime negative expression with side effect evaluated once for multiple objects
    calls = 0
    allocate(character(len=next_neg()) :: s1, s2)
    if (calls /= 1) error stop 11
    if (len(s1) /= 0) error stop 12
    if (len(s2) /= 0) error stop 13
    deallocate(s1, s2)

    ! Allocatable array of deferred-length characters with negative length
    n = -4
    allocate(character(len=n) :: a(3))
    if (.not. allocated(a)) error stop 14
    if (size(a) /= 3) error stop 15
    if (len(a) /= 0) error stop 16
    deallocate(a)

    ! Non-default integer kind (integer(8))
    n8 = -5_8
    allocate(character(len=n8) :: s)
    if (.not. allocated(s)) error stop 17
    if (len(s) /= 0) error stop 18
    deallocate(s)

contains

    integer function next_neg()
        calls = calls + 1
        next_neg = -calls
    end function next_neg

end program allocate_char_neg_len_01
