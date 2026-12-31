program class_star_pointer_03
    implicit none

    type :: base_t
        integer :: x = 0
    end type

    type, extends(base_t) :: sub_t
        integer :: y = 0
    end type

    character(2), target :: a(4)
    character(2), target :: b(4)
    character(2), target :: a2(2, 3)
    character(2), target :: a_big(100)
    integer, target :: iv(4)
    type(sub_t), target :: sv(3)
    class(*), pointer :: p(:)
    class(*), pointer :: p3(:)
    class(*), pointer :: p2(:, :)
    class(base_t), pointer :: bp(:)
    integer :: i, s

    a = ["ab", "cd", "ef", "gh"]

    ! Full character array section (issue #22425)
    p => a(:)
    if (.not. associated(p)) error stop 1
    if (size(p) /= 4) error stop 2
    select type (p)
    type is (character(len=*))
        if (size(p) /= 4) error stop 3
        if (len(p) /= 2) error stop 4
        if (p(1) /= "ab" .or. p(2) /= "cd" .or. p(3) /= "ef" .or. p(4) /= "gh") error stop 5
    class default
        error stop 6
    end select

    ! Contiguous character sub-section
    p => a(2:3)
    if (size(p) /= 2) error stop 7
    select type (p)
    type is (character(len=*))
        if (size(p) /= 2) error stop 8
        if (len(p) /= 2) error stop 9
        if (p(1) /= "cd" .or. p(2) /= "ef") error stop 10
    class default
        error stop 11
    end select

    ! Non-contiguous (strided) character section + writeback mutation
    p => a(1:4:2)
    select type (p)
    type is (character(len=*))
        if (size(p) /= 2) error stop 12
        if (len(p) /= 2) error stop 13
        if (p(1) /= "ab" .or. p(2) /= "ef") error stop 14
        p(2) = "xy"
    class default
        error stop 15
    end select
    if (a(1) /= "ab" .or. a(2) /= "cd" .or. a(3) /= "xy" .or. a(4) /= "gh") error stop 16

    ! Negative-stride character section
    p => a(4:1:-2)
    select type (p)
    type is (character(len=*))
        if (size(p) /= 2) error stop 17
        if (len(p) /= 2) error stop 18
        if (p(1) /= "gh" .or. p(2) /= "cd") error stop 19
    class default
        error stop 20
    end select

    ! Whole character array (not a section)
    p => a
    select type (p)
    type is (character(len=*))
        if (size(p) /= 4) error stop 21
        if (len(p) /= 2) error stop 22
        if (p(1) /= "ab" .or. p(2) /= "cd" .or. p(3) /= "xy" .or. p(4) /= "gh") error stop 23
    class default
        error stop 24
    end select

    ! Zero-sized character section
    p => a(2:1)
    select type (p)
    type is (character(len=*))
        if (size(p) /= 0) error stop 25
        if (len(p) /= 2) error stop 26
    class default
        error stop 27
    end select

    ! 2D strided character array section
    a2 = reshape(["11", "21", "12", "22", "13", "23"], [2, 3])
    p2 => a2(:, 1:3:2)
    select type (p2)
    type is (character(len=*))
        if (any(shape(p2) /= [2, 2])) error stop 28
        if (len(p2) /= 2) error stop 29
        if (p2(1, 1) /= "11" .or. p2(2, 1) /= "21") error stop 30
        if (p2(1, 2) /= "13" .or. p2(2, 2) /= "23") error stop 31
    class default
        error stop 32
    end select

    ! Non-character (integer) strided section to class(*) pointer
    iv = [10, 20, 30, 40]
    p => iv(1:4:2)
    select type (p)
    type is (integer)
        if (size(p) /= 2) error stop 33
        if (p(1) /= 10 .or. p(2) /= 30) error stop 34
        p(2) = 99
    class default
        error stop 35
    end select
    if (iv(3) /= 99) error stop 36

    ! Derived-type strided section to class(base_t) pointer
    sv(1) = sub_t(1, 10)
    sv(2) = sub_t(2, 20)
    sv(3) = sub_t(3, 30)
    bp => sv(1:3:2)
    select type (bp)
    type is (sub_t)
        if (size(bp) /= 2) error stop 37
        if (bp(1)%x /= 1 .or. bp(1)%y /= 10) error stop 38
        if (bp(2)%x /= 3 .or. bp(2)%y /= 30) error stop 39
    class default
        error stop 40
    end select

    ! Escaping pointer from subroutine (`intent(out)`): section and whole array
    a = ["ab", "cd", "ef", "gh"]
    call bind_section(a, p)
    call clobber_stack(s)
    if (s == 0) error stop 41
    select type (p)
    type is (character(len=*))
        if (size(p) /= 2) error stop 42
        if (len(p) /= 2) error stop 43
        if (p(1) /= "ab" .or. p(2) /= "ef") error stop 44
        p(1) = "zz"
    class default
        error stop 45
    end select
    if (a(1) /= "zz" .or. a(2) /= "cd" .or. a(3) /= "ef" .or. a(4) /= "gh") error stop 46

    call bind_whole(a, p)
    call clobber_stack(s)
    if (s == 0) error stop 47
    select type (p)
    type is (character(len=*))
        if (size(p) /= 4) error stop 48
        if (len(p) /= 2) error stop 49
        if (p(1) /= "zz" .or. p(2) /= "cd" .or. p(3) /= "ef" .or. p(4) /= "gh") error stop 50
        p(4) = "ww"
    class default
        error stop 51
    end select
    if (a(4) /= "ww") error stop 52

    ! Repeated reassignment in a loop (must not stack overflow or leak unboundedly)
    a_big = "ok"
    a_big(1) = "s1"
    a_big(100) = "e9"
    do i = 1, 10000
        p => a_big(:)
    end do
    select type (p)
    type is (character(len=*))
        if (size(p) /= 100) error stop 53
        if (len(p) /= 2) error stop 54
        if (p(1) /= "s1" .or. p(50) /= "ok" .or. p(100) /= "e9") error stop 55
    class default
        error stop 56
    end select

    ! Aliasing polymorphic pointer (`p3 => p`), then reassociating `p`
    a = ["ab", "cd", "ef", "gh"]
    b = ["11", "22", "33", "44"]
    p => a(1:4:2)
    p3 => p
    p => b(1:2)
    select type (p3)
    type is (character(len=*))
        if (size(p3) /= 2) error stop 57
        if (len(p3) /= 2) error stop 58
        if (p3(1) /= "ab" .or. p3(2) /= "ef") error stop 59
        p3(2) = "qq"
    class default
        error stop 60
    end select
    if (a(3) /= "qq") error stop 61
    select type (p)
    type is (character(len=*))
        if (p(1) /= "11" .or. p(2) /= "22") error stop 62
    class default
        error stop 63
    end select

    ! Aliasing polymorphic pointer (`p3 => p`), then nullifying `p`
    p3 => p
    nullify(p)
    select type (p3)
    type is (character(len=*))
        if (size(p3) /= 2) error stop 64
        if (p3(1) /= "11" .or. p3(2) /= "22") error stop 65
        p3(1) = "99"
    class default
        error stop 66
    end select
    if (b(1) /= "99") error stop 67

    ! Polymorphic section alias (`p3 => p(:)`), then reassociating `p`
    a = ["ab", "cd", "ef", "gh"]
    p => a(1:4:2)
    p3 => p(:)
    p => b(1:2)
    select type (p3)
    type is (character(len=*))
        if (size(p3) /= 2) error stop 68
        if (p3(1) /= "ab" .or. p3(2) /= "ef") error stop 69
        p3(1) = "mm"
    class default
        error stop 70
    end select
    if (a(1) /= "mm") error stop 71

    ! Self-association (`p => p`) and self-section (`p => p(:)`)
    a = ["ab", "cd", "ef", "gh"]
    p => a(1:4:2)
    p => p
    select type (p)
    type is (character(len=*))
        if (p(1) /= "ab" .or. p(2) /= "ef") error stop 72
    class default
        error stop 73
    end select
    p => p(:)
    select type (p)
    type is (character(len=*))
        if (p(1) /= "ab" .or. p(2) /= "ef") error stop 74
    class default
        error stop 75
    end select

    ! Escaping alias from subroutine where local pointer is finalized on return
    a = ["ab", "cd", "ef", "gh"]
    call bind_alias(a, p3)
    call clobber_stack(s)
    if (s == 0) error stop 76
    select type (p3)
    type is (character(len=*))
        if (size(p3) /= 2) error stop 77
        if (p3(1) /= "ab" .or. p3(2) /= "ef") error stop 78
        p3(1) = "vv"
    class default
        error stop 79
    end select
    if (a(1) /= "vv") error stop 80

    print *, "ok"

contains

    subroutine bind_alias(arr, out_ptr)
        character(2), target, intent(inout) :: arr(:)
        class(*), pointer, intent(out) :: out_ptr(:)
        class(*), pointer :: local_p(:)
        local_p => arr(1:4:2)
        out_ptr => local_p
    end subroutine bind_alias

    subroutine bind_section(arr, ptr)
        character(2), target, intent(inout) :: arr(:)
        class(*), pointer, intent(out) :: ptr(:)
        ptr => arr(1:4:2)
    end subroutine bind_section

    subroutine bind_whole(arr, ptr)
        character(2), target, intent(inout) :: arr(:)
        class(*), pointer, intent(out) :: ptr(:)
        ptr => arr
    end subroutine bind_whole

    subroutine clobber_stack(res)
        integer, intent(out) :: res
        integer :: buf(4096)
        integer :: k
        do k = 1, 4096
            buf(k) = k * 37
        end do
        res = buf(1) + buf(4096)
    end subroutine clobber_stack
end program class_star_pointer_03
