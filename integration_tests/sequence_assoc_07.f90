module sequence_assoc_07_mod
    ! A default character array is associated with an explicit-shape dummy by
    ! the sequence of its characters: the lengths of the elements do not have
    ! to agree (F2023 15.5.2.12).
    implicit none
    integer, private :: hidden_len = 3
contains

    subroutine fill(n, len1, key)
        integer, intent(in) :: n, len1
        character(len=1), intent(inout) :: key(len1, n)
        integer :: i, j
        do j = 1, n
            do i = 1, len1
                key(i, j) = achar(iachar('a') + i + j - 2)
            end do
        end do
    end subroutine

    subroutine caller(n, len1, key)
        integer, intent(in) :: n, len1
        character(len=len1), allocatable, intent(inout) :: key(:)
        call fill(n, len1, key)
    end subroutine

    subroutine assumed_length(n, key)
        integer, intent(in) :: n
        character(len=*), intent(inout) :: key(:)
        call fill(n, len(key), key)
    end subroutine

    subroutine join3(a, s)
        character(len=3), intent(in) :: a(4)
        character(len=*), intent(out) :: s
        s = a(1) // "|" // a(2) // "|" // a(3) // "|" // a(4)
    end subroutine

    subroutine join_n(a, s, n, l)
        integer, intent(in) :: n, l
        character(len=l), intent(in) :: a(n)
        character(len=*), intent(out) :: s
        integer :: i
        s = ""
        do i = 1, n
            s = trim(s) // a(i) // "|"
        end do
    end subroutine

    subroutine join_fixed(a, s, l)
        integer, intent(in) :: l
        character(len=l), intent(in) :: a(4)
        character(len=*), intent(out) :: s
        s = a(1) // "|" // a(2) // "|" // a(3) // "|" // a(4)
    end subroutine

    subroutine join_hidden(a, s, n)
        integer, intent(in) :: n
        character(len=hidden_len), intent(in) :: a(n)
        character(len=*), intent(out) :: s
        s = a(1) // "|" // a(n)
    end subroutine

    subroutine longer(a, s, n)
        integer, intent(in) :: n
        character(len=6), intent(in) :: a(n)
        character(len=*), intent(out) :: s
        s = a(1) // "|" // a(n)
    end subroutine

    subroutine length_from_element(a, s, k)
        integer, intent(in) :: k(:)
        character(len=k(2)), intent(in) :: a(2)
        character(len=*), intent(out) :: s
        s = a(1) // "|" // a(2)
    end subroutine

    subroutine length_from_assumed_size(a, s, k)
        integer, intent(in) :: k(*)
        character(len=k(2)), intent(in) :: a(4)
        character(len=*), intent(out) :: s
        s = a(1) // "|" // a(4)
    end subroutine

    subroutine length_from_size(a, s, k)
        integer, intent(in) :: k(:)
        character(len=size(k)), intent(in) :: a(2)
        character(len=*), intent(out) :: s
        s = a(1) // "|" // a(2)
    end subroutine

    subroutine length_from_sum(a, s, k)
        integer, intent(in) :: k(:)
        character(len=sum(k)), intent(in) :: a(size(k))
        character(len=*), intent(out) :: s
        s = a(1) // "|" // a(size(k))
    end subroutine

    elemental function twice(c) result(r)
        character(len=*), intent(in) :: c
        character(len=len(c)+len(c)) :: r
        r(:len(c)) = c
        r(len(c)+1:) = c
    end function

    subroutine last_extent_assumed(a, s, m)
        integer, intent(in) :: m
        character(len=1), intent(in) :: a(m, *)
        character(len=*), intent(out) :: s
        s = a(1, 1) // a(m, 1) // a(1, 2) // a(m, 2)
    end subroutine

end module

program sequence_assoc_07
    use sequence_assoc_07_mod
    implicit none
    character(len=4), allocatable :: k(:)
    character(len=6), allocatable :: six(:)
    character(len=:), allocatable :: d(:)
    character(len=6), target :: t(4)
    character(len=6), pointer :: p(:)
    character(len=3) :: three(4), f(2)
    character(len=40) :: s
    integer :: n3, one, counts(4)

    ! Elements of the dummy are single characters
    allocate(k(3))
    k = "zzzz"
    call caller(3, 4, k)
    if (k(1) /= "abcd" .or. k(2) /= "bcde" .or. k(3) /= "cdef") error stop 1
    k = "zzzz"
    call assumed_length(2, k)
    if (k(1) /= "abcd" .or. k(2) /= "bcde" .or. k(3) /= "zzzz") error stop 2
    call fill(1, 6, f)
    if (f(1) /= "abc" .or. f(2) /= "def") error stop 3

    ! Elements of the dummy are shorter
    t = ["oneONE", "twoTWO", "sixSIX", "tenTEN"]
    n3 = 3
    allocate(six(2))
    six = t(1:2)
    call join3(six, s)
    if (s /= "one|ONE|two|TWO") error stop 4
    call join3(t(2:3), s)
    if (s /= "two|TWO|six|SIX") error stop 5
    call join3(t(1:4:3), s)
    if (s /= "one|ONE|ten|TEN") error stop 6
    call join_n(six, s, 4, 3)
    if (s /= "one|ONE|two|TWO|") error stop 7
    call join_n(t(3:4), s, n3 + 1, n3)
    if (s /= "six|SIX|ten|TEN|") error stop 8
    call join_fixed(t(3:4), s, n3)
    if (s /= "six|SIX|ten|TEN") error stop 9
    call join_fixed(six, s, 3)
    if (s /= "one|ONE|two|TWO") error stop 10
    call join_hidden(six, s, 4)
    if (s /= "one|TWO") error stop 11
    p => t(2:4)
    call join3(p, s)
    if (s /= "two|TWO|six|SIX") error stop 12
    call join_fixed(p, s, n3)
    if (s /= "two|TWO|six|SIX") error stop 13
    allocate(character(len=6) :: d(2))
    d = t(3:4)
    call join_n(d, s, 4, 3)
    if (s /= "six|SIX|ten|TEN|") error stop 14
    call last_extent_assumed(d, s, 4)
    if (s /= "sSIe") error stop 15

    ! Elements of the dummy are longer
    three = ["abc", "def", "ghi", "jkl"]
    call longer(three(1:4), s, 2)
    if (s /= "abcdef|ghijkl") error stop 16

    one = 1
    deallocate(k)
    allocate(k(5))
    k = ["abcd", "efgh", "ijkl", "mnop", "qrst"]
    call longer(k(1:3), s, one)
    if (s /= "abcdef|abcdef") error stop 18
    call longer(k(1:5:2), s, one + 1)
    if (s /= "abcdij|klqrst") error stop 19
    call longer(k(5:1:-1), s, one + 2)
    if (s /= "qrstmn|efghab") error stop 20

    ! The length of the dummy depends on a section
    counts = [1, 3, 2, 1]
    call length_from_element(k, s, counts(1:3:2))
    if (s /= "ab|cd") error stop 21
    call length_from_element(k(2:4:2), s, counts(4:1:-2))
    if (s /= "efg|hmn") error stop 22
    call length_from_size(k, s, counts(1:3))
    if (s /= "abc|def") error stop 23
    call length_from_size(k(1:5:4), s, counts(::3))
    if (s /= "ab|cd") error stop 24
    call length_from_sum(k, s, counts(3:4))
    if (s /= "abc|def") error stop 25
    call length_from_sum(k(5:1:-1), s, counts(2:3))
    if (s /= "qrstm|nopij") error stop 26

    call length_from_element(k(5:1:-1), s, counts(2:3) + one)
    if (s /= "qrs|tmn") error stop 27
    call length_from_assumed_size(k, s, counts)
    if (s /= "abc|jkl") error stop 28

    ! The actual argument is the result of an elemental function
    call join_n(twice(k(1:3:2)), s, 2, 6)
    if (s /= "abcdab|cdijkl|") error stop 29
    call length_from_size(twice(k(2:3)), s, counts(:3))
    if (s /= "efg|hef") error stop 30

    ! Any number of elements of length zero fits
    call join_n(six, s, 100, 0)
    if (s /= repeat("|", 40)) error stop 17
    print *, "ok"
end program
