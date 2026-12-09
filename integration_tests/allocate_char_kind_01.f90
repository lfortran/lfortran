module allocate_char_kind_01_mod
    use, intrinsic :: iso_c_binding, only: c_char, c_null_char
    implicit none
contains
    subroutine to_chararray(string, chars)
        character(kind=c_char, len=*), intent(in) :: string
        character(kind=c_char), dimension(:), allocatable, intent(out) :: chars
        integer :: i
        allocate(character(kind=c_char) :: chars(len(string) + 1))
        do i = 1, len(string)
            chars(i) = string(i:i)
        end do
        chars(len(string) + 1) = c_null_char
    end subroutine to_chararray
end module allocate_char_kind_01_mod

program allocate_char_kind_01
    use allocate_char_kind_01_mod, only: to_chararray
    use, intrinsic :: iso_c_binding, only: c_char, c_null_char
    implicit none

    character(kind=c_char), allocatable :: ca(:)
    character, allocatable :: c1
    character(kind=c_char), allocatable :: c2
    character(len=:), allocatable :: s, m1, m2, da(:)
    character(kind=c_char), pointer :: p(:)
    character(kind=4, len=:), allocatable :: w, wa(:)
    class(*), allocatable :: u

    ! Array of character(kind=c_char) allocated without explicit LEN (#19475)
    call to_chararray("abc", ca)
    if (size(ca) /= 4) error stop 1
    if (len(ca) /= 1) error stop 2
    if (ca(1) /= "a" .or. ca(2) /= "b" .or. ca(3) /= "c" .or. ca(4) /= c_null_char) error stop 3
    deallocate(ca)

    ! Scalar character allocatables with kind=1 and kind=c_char (no LEN)
    allocate(character(kind=1) :: c1)
    if (len(c1) /= 1) error stop 4
    c1 = "z"
    if (c1 /= "z") error stop 5
    deallocate(c1)

    allocate(character(kind=c_char) :: c2)
    if (len(c2) /= 1) error stop 6
    c2 = "q"
    if (c2 /= "q") error stop 7
    deallocate(c2)

    ! Deferred-length scalar allocated with kind-only and kind+len type-specs
    allocate(character(kind=c_char) :: s)
    if (len(s) /= 1) error stop 8
    s = "x"
    if (s /= "x") error stop 9
    deallocate(s)

    allocate(character(kind=1) :: s)
    if (len(s) /= 1) error stop 10
    s = "y"
    if (s /= "y") error stop 11
    deallocate(s)

    allocate(character(kind=c_char, len=4) :: s)
    if (len(s) /= 4) error stop 12
    s = "test"
    if (s /= "test") error stop 13
    deallocate(s)

    allocate(character(len=3, kind=c_char) :: s)
    if (len(s) /= 3) error stop 14
    s = "foo"
    if (s /= "foo") error stop 15
    deallocate(s)

    allocate(character(4, kind=c_char) :: s)
    if (len(s) /= 4) error stop 16
    s = "abcd"
    if (s /= "abcd") error stop 17
    deallocate(s)

    allocate(character(3, 1) :: s)
    if (len(s) /= 3) error stop 18
    s = "bar"
    if (s /= "bar") error stop 19
    deallocate(s)

    ! Deferred-length array allocated with character(kind=c_char) (no LEN)
    allocate(character(kind=c_char) :: da(3))
    if (len(da) /= 1) error stop 20
    if (size(da) /= 3) error stop 21
    da(1) = "u"
    da(2) = "v"
    da(3) = "w"
    if (da(1) /= "u" .or. da(2) /= "v" .or. da(3) /= "w") error stop 22
    deallocate(da)

    ! Multiple objects sharing a kind-only character type-spec
    allocate(character(kind=c_char) :: m1, m2)
    if (len(m1) /= 1 .or. len(m2) /= 1) error stop 23
    m1 = "1"
    m2 = "2"
    if (m1 /= "1" .or. m2 /= "2") error stop 24
    deallocate(m1, m2)

    ! Pointer array with character(kind=c_char)
    allocate(character(kind=c_char) :: p(2))
    if (len(p) /= 1 .or. size(p) /= 2) error stop 25
    p(1) = "h"
    p(2) = "i"
    if (p(1) /= "h" .or. p(2) /= "i") error stop 26
    deallocate(p)

    ! Non-default character kind (kind=4) without explicit LEN
    allocate(character(kind=4) :: w)
    if (len(w) /= 1) error stop 27
    w = 4_"k"
    if (w /= 4_"k") error stop 28
    deallocate(w)

    allocate(character(kind=4) :: wa(2))
    if (len(wa) /= 1 .or. size(wa) /= 2) error stop 29
    wa(1) = 4_"m"
    wa(2) = 4_"n"
    if (wa(1) /= 4_"m" .or. wa(2) /= 4_"n") error stop 30
    deallocate(wa)

    ! Unlimited polymorphic with character(kind=c_char) (no LEN)
    allocate(character(kind=c_char) :: u)
    select type (u)
    type is (character(kind=1, len=*))
        if (len(u) /= 1) error stop 31
        u = "p"
        if (u /= "p") error stop 32
    type is (character(kind=4, len=*))
        error stop 33
    class default
        error stop 34
    end select
    deallocate(u)

    ! Unlimited polymorphic with kind=4 (proves evaluated kind end-to-end)
    allocate(character(kind=4) :: u)
    select type (u)
    type is (character(kind=4, len=*))
        if (len(u) /= 1) error stop 35
        u = 4_"a"
        if (u /= 4_"a") error stop 36
    type is (character(kind=1, len=*))
        error stop 37
    class default
        error stop 38
    end select
    deallocate(u)

    allocate(character(3, 4) :: u)
    select type (u)
    type is (character(kind=4, len=*))
        if (len(u) /= 3) error stop 39
        u = 4_"xyz"
        if (u /= 4_"xyz") error stop 40
    type is (character(kind=1, len=*))
        error stop 41
    class default
        error stop 42
    end select
    deallocate(u)

    allocate(character(2, kind=4) :: u)
    select type (u)
    type is (character(kind=4, len=*))
        if (len(u) /= 2) error stop 43
        u = 4_"ab"
        if (u /= 4_"ab") error stop 44
    type is (character(kind=1, len=*))
        error stop 45
    class default
        error stop 46
    end select
    deallocate(u)

    print *, "ok"
end program allocate_char_kind_01
