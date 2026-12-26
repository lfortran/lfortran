! reshape of character arrays with pad= and order=, and of size or length zero,
! where the size or the length is only known at run time
module character_reshape_02_m
    implicit none
contains
    subroutine padded(a, pad, expected)
        character(len=*), intent(in) :: a(:)
        character(len=*), intent(in) :: pad(:)
        character(len=*), intent(in) :: expected(:)
        character(len=2) :: r(2, 3), line(6)
        character(len=4) :: longer(2, 3)
        character(len=1) :: shorter(6)
        character(len=:), allocatable :: deferred(:)
        integer :: i, j, n
        n = 3
        r = reshape(a, [2, 3], pad=pad)
        longer = reshape(a, [2, n], pad=pad)
        shorter = reshape(a, [2*n], pad)
        line = [r]
        if (any(line /= expected)) error stop
        if (any([longer] /= expected)) error stop
        if (any(shorter /= expected(:)(1:1))) error stop
        allocate(character(len=len(a)) :: deferred(6))
        deferred = reshape(a, [6], pad=pad)
        if (len(deferred) /= len(a)) error stop
        if (any(deferred /= expected)) error stop
        ! order=[2, 1] fills the result row by row
        r = reshape(a, [2, 3], pad=pad, order=[2, 1])
        do i = 1, 2
            do j = 1, 3
                if (r(i, j) /= expected((i - 1)*3 + j)) error stop
            end do
        end do
    end subroutine

    subroutine permuted(a, order)
        character(len=*), intent(in) :: a(:)
        integer, intent(in) :: order(:)
        character(len=len(a)) :: r(2, 3, 4)
        character(len=:), allocatable :: s(:, :, :)
        integer :: i(3), extents(3), k
        extents = [2, 3, 4]
        r = reshape(a, extents, order=order)
        allocate(character(len=len(a)) :: s(2, 3, 4))
        s = reshape(source=a, shape=extents, order=order(:))
        i = 1
        do k = 1, 24
            if (r(i(1), i(2), i(3)) /= a(k)) error stop
            if (s(i(1), i(2), i(3)) /= a(k)) error stop
            i(order(1)) = i(order(1)) + 1
            if (i(order(1)) > extents(order(1))) then
                i(order(1)) = 1
                i(order(2)) = i(order(2)) + 1
                if (i(order(2)) > extents(order(2))) then
                    i(order(2)) = 1
                    i(order(3)) = i(order(3)) + 1
                end if
            end if
        end do
    end subroutine

    subroutine empty(a, n)
        character(len=*), intent(in) :: a(:)
        integer, intent(in) :: n
        character(len=2), allocatable :: r(:, :)
        character(len=0) :: none(2)
        character(len=3) :: blank(2)
        character(len=:), allocatable :: zero(:)
        integer :: l
        allocate(r(n, 2))
        r = reshape(a(1:n), [n, 2])
        if (size(r) /= 0 .or. any(shape(r) /= [0, 2])) error stop
        blank = reshape(a(1:n), [2], pad=["xz", "yw"])
        if (any(blank /= ["xz", "yw"])) error stop
        ! Length zero
        l = n
        none = reshape(a(:)(1:l), [2])
        blank = reshape(a(:)(1:l), [2])
        if (any(blank /= "")) error stop
        allocate(character(len=0) :: zero(2))
        zero = reshape(none, [2])
        if (len(zero) /= 0 .or. size(zero) /= 2) error stop
    end subroutine
end module

program character_reshape_02
    use character_reshape_02_m
    implicit none
    character(len=2) :: words(4), many(24)
    character(len=2), allocatable :: pad(:)
    integer :: i

    words = ["ab", "cd", "ef", "gh"]
    ! pad is as long as needed, longer, and shorter
    call padded(words, ["ij", "kl"], ["ab", "cd", "ef", "gh", "ij", "kl"])
    call padded(words, ["ij", "kl", "mn"], ["ab", "cd", "ef", "gh", "ij", "kl"])
    call padded(words, ["--"], ["ab", "cd", "ef", "gh", "--", "--"])
    call padded(words(4:1:-1), words(1:3:2), ["gh", "ef", "cd", "ab", "ab", "ef"])
    call padded(words(2:2), words(3:4), ["cd", "ef", "gh", "ef", "gh", "ef"])
    call padded(words(1:0), words(3:4), ["ef", "gh", "ef", "gh", "ef", "gh"])
    allocate(pad(0))
    call padded([words, words], pad, ["ab", "cd", "ef", "gh", "ab", "cd"])

    do i = 1, 24
        many(i) = achar(iachar("a") + i - 1)//achar(iachar("z") - i)
    end do
    call permuted(many, [1, 2, 3])
    call permuted(many, [1, 3, 2])
    call permuted(many, [2, 1, 3])
    call permuted(many, [2, 3, 1])
    call permuted(many, [3, 1, 2])
    call permuted(many, [3, 2, 1])
    call permuted(many(24:1:-1), [3, 1, 2])

    call empty(words, 0)
end program
