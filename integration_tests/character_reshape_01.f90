! reshape of character arrays whose size or length is only known at run time,
! assigned to variables of the same and of another character length
module character_reshape_01_m
    implicit none
    type :: table
        character(len=3) :: fixed(6)
        character(len=3), allocatable :: names(:)
        character(len=:), allocatable :: labels(:)
        character(len=2) :: grid(2, 3)
    end type
contains
    function doubled(a) result(r)
        character(len=4), intent(in) :: a(:)
        character(len=4) :: r(size(a), 2)
        r = reshape([a, a], [size(a), 2])
    end function

    subroutine assumed_shape(a, expected)
        character(len=*), intent(in) :: a(:)
        character(len=*), intent(in) :: expected(:)
        character(len=3) :: same(2, 3)
        character(len=5) :: longer(2, 3)
        character(len=2) :: shorter(2, 3)
        character(len=len(a)) :: automatic(size(a))
        character(len=:), allocatable :: deferred(:, :)
        same = reshape(a, [2, 3])
        call check(same, expected)
        longer = reshape(a, [2, 3])
        call check(longer, expected)
        shorter = reshape(a, [2, 3])
        call check(shorter, expected(:)(1:2))
        automatic = reshape(a, [size(a)])
        if (any(automatic /= expected)) error stop
        allocate(character(len=len(a)) :: deferred(2, 3))
        deferred = reshape(a, [2, 3])
        if (len(deferred) /= len(a)) error stop
        call check(deferred, expected)
    end subroutine

    subroutine assumed_rank_2(a, expected)
        character(len=3), intent(in) :: a(:, 0:)
        character(len=*), intent(in) :: expected(:)
        character(len=3) :: r(3, 2), line(6)
        r = reshape(a, [3, 2])
        call check(r, expected)
        line = reshape(a, [6])
        if (any(line /= expected)) error stop
    end subroutine

    subroutine explicit_shape(n, l, a, expected)
        integer, intent(in) :: n, l
        character(len=l), intent(in) :: a(n)
        character(len=*), intent(in) :: expected(:)
        character(len=l) :: r(2, n/2)
        character(len=l + 2) :: longer(n/2, 2)
        r = reshape(a, [2, n/2])
        call check(r, expected)
        longer = reshape(a, [n/2, 2])
        call check(longer, expected)
    end subroutine

    subroutine define(w, a)
        character(len=*), intent(inout) :: w(:)
        character(len=*), intent(in) :: a(:)
        w = reshape(a, [size(w)])
    end subroutine

    subroutine check(r, expected)
        character(len=*), intent(in) :: r(:, :)
        character(len=*), intent(in) :: expected(:)
        integer :: i, j, k
        k = 0
        if (size(r) /= size(expected)) error stop
        do j = 1, size(r, 2)
            do i = 1, size(r, 1)
                k = k + 1
                if (r(i, j) /= expected(k)) error stop
            end do
        end do
    end subroutine
end module

program character_reshape_01
    use character_reshape_01_m
    implicit none
    character(len=3), parameter :: words(6) = &
        ["abc", "def", "ghi", "jkl", "mno", "pqr"]
    character(len=3), target :: fixed(6)
    character(len=3) :: grid(2, 3), result(2, 3), wide(12)
    character(len=4) :: pair(2, 2)
    character(len=5) :: longer(2, 3)
    character(len=2) :: shorter(2, 3)
    character(len=3), allocatable :: source(:), target_array(:, :)
    character(len=:), allocatable :: deferred(:), deferred_result(:, :)
    character(len=3), pointer :: p(:)
    type(table) :: t
    integer :: n, i, extents(0:1)

    fixed = words
    grid = reshape(words, [2, 3])
    n = 6

    pair = doubled(["east", "west"])
    if (any(pair(:, 1) /= ["east", "west"])) error stop
    if (any(pair(:, 2) /= ["east", "west"])) error stop

    call assumed_shape(fixed, words)
    call assumed_shape(fixed(6:1:-1), words(6:1:-1))
    do i = 1, 6
        wide(2*i - 1) = words(i)
        wide(2*i) = "???"
    end do
    call assumed_shape(wide(1::2), words)
    call assumed_rank_2(grid, words)
    call explicit_shape(n, 3, fixed, words)

    ! Fixed size and length, assigned to another length
    longer = reshape(fixed, [2, 3])
    call check(longer, words)
    shorter = reshape(fixed, [2, 3])
    call check(shorter, words(:)(1:2))

    ! Sections, also of the target
    result = reshape(fixed(1:n), [2, n/2])
    call check(result, words)
    result = reshape(fixed(n:1:-1), [2, n/2])
    call check(result, words(6:1:-1))
    result = "..."
    result(:, 1:3:2) = reshape(fixed(3:n), [2, 2])
    call check(result, ["ghi", "jkl", "...", "...", "mno", "pqr"])
    call define(wide(2::2), fixed(1:n))
    if (any(wide(1::2) /= words) .or. any(wide(2::2) /= words)) error stop
    call define(wide(4:6), grid(1, :))
    if (any(wide(4:6) /= ["abc", "ghi", "mno"])) error stop

    ! Allocatable and pointer arrays
    allocate(source(6))
    source = words
    result = reshape(source, [2, 3])
    call check(result, words)
    allocate(target_array(2, 3))
    target_array = reshape(source, [2, 3])
    call check(target_array, words)
    source = reshape(source(n:1:-1), [n])
    if (any(source /= words(6:1:-1))) error stop
    p => fixed
    result = reshape(p, [2, 3])
    call check(result, words)
    p => fixed(5:1:-2)
    source = "..."
    source(1:3) = reshape(p, [3])
    if (any(source /= ["mno", "ghi", "abc", "...", "...", "..."])) error stop

    ! Deferred length
    allocate(character(len=3) :: deferred(6))
    deferred = words
    result = reshape(deferred, [2, 3])
    call check(result, words)
    allocate(character(len=3) :: deferred_result(3, 2))
    deferred_result = reshape(deferred, [3, 2])
    call check(deferred_result, words)
    deferred = reshape(fixed, [6])
    if (len(deferred) /= 3 .or. any(deferred /= words)) error stop

    ! The shape is a variable
    extents = [3, 2]
    deferred_result = reshape(fixed, extents)
    call check(deferred_result, words)
    target_array = reshape(fixed, extents(1:0:-1))
    call check(target_array, words)

    ! Array constructors
    result = reshape([character(len=3) :: "abc", "de", "f", "ghi", "jk", "l"], [2, n/2])
    call check(result, [character(len=3) :: "abc", "de", "f", "ghi", "jk", "l"])
    result = reshape([(fixed(i), i = 6, 1, -1)], [2, n/2])
    call check(result, words(6:1:-1))
    result = reshape([fixed(1:n/2), fixed(n/2 + 1:n)], [2, 3])
    call check(result, words)

    ! Components of derived types
    t%fixed = words
    allocate(t%names(6), source=words)
    allocate(character(len=3) :: t%labels(6))
    t%labels = words(6:1:-1)
    result = reshape(t%fixed, [2, 3])
    call check(result, words)
    result = reshape(t%names, [2, n/2])
    call check(result, words)
    result = reshape(t%labels, [2, 3])
    call check(result, words(6:1:-1))
    t%grid = reshape(t%names, [2, 3])
    call check(t%grid, words(:)(1:2))
    t%names = reshape(t%grid, [n])
    if (any(t%names /= words(:)(1:2))) error stop
    t%labels = reshape(fixed(1:n), [n])
    if (any(t%labels /= words)) error stop
end program
