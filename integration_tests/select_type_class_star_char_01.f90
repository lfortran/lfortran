module select_type_class_star_char_01_mod
    use iso_c_binding, only: c_char, c_int
    implicit none

    type :: seq_t
        sequence
        character(len=4) :: name
    end type

    type, bind(c) :: bc_t
        character(kind=c_char) :: c
        integer(c_int) :: n
    end type
contains
    subroutine from_dummy(source, val)
        character(*), intent(in) :: source
        class(*), intent(inout) :: val
        select type (val)
        type is (character(*))
            val = source
        end select
    end subroutine

    subroutine from_local(val)
        class(*), intent(inout) :: val
        character(len=5) :: loc
        loc = "abc"
        select type (val)
        type is (character(*))
            val = loc
        end select
    end subroutine

    subroutine from_concat(source, val)
        character(*), intent(in) :: source
        class(*), intent(inout) :: val
        select type (val)
        type is (character(*))
            val = source // "x"
        end select
    end subroutine

    subroutine from_dummy_assoc(source, val)
        character(*), intent(in) :: source
        class(*), intent(inout) :: val
        select type (v => val)
        type is (character(*))
            v = source
        end select
    end subroutine

    subroutine from_seq_member(val)
        class(*), intent(inout) :: val
        type(seq_t) :: d
        d%name = "seqq"
        select type (val)
        type is (character(*))
            val = d%name
        end select
    end subroutine

    subroutine from_bindc_member(val)
        class(*), intent(inout) :: val
        type(bc_t) :: d
        d%c = "Q"
        d%n = 1
        select type (val)
        type is (character(*))
            val = d%c
        end select
    end subroutine

    subroutine set_elem(r, i)
        class(*), intent(inout) :: r(:)
        integer, intent(in) :: i
        call from_dummy("xy", r(i))
    end subroutine
end module

program select_type_class_star_char_01
    use select_type_class_star_char_01_mod
    implicit none
    character(len=5) :: s
    character(len=3) :: t
    character(len=4) :: a(3)
    integer :: i

    s = "-----"
    call from_dummy("hi", s)
    if (s /= "hi") error stop 1
    if (s(3:5) /= "   ") error stop 2

    s = "-----"
    call from_dummy("hello world", s)
    if (s /= "hello") error stop 3

    s = "-----"
    call from_local(s)
    if (s /= "abc") error stop 4
    if (s(4:5) /= "  ") error stop 5

    t = "---"
    call from_local(t)
    if (t /= "abc") error stop 6

    s = "-----"
    call from_concat("ab", s)
    if (s /= "abx") error stop 7
    if (s(4:5) /= "  ") error stop 8

    s = "-----"
    call from_dummy_assoc("q", s)
    if (s /= "q") error stop 9
    if (s(2:5) /= "    ") error stop 10

    s = "-----"
    call from_seq_member(s)
    if (s /= "seqq") error stop 13
    if (s(5:5) /= " ") error stop 14

    t = "---"
    call from_seq_member(t)
    if (t /= "seq") error stop 15

    t = "---"
    call from_bindc_member(t)
    if (t /= "Q") error stop 16
    if (t(2:3) /= "  ") error stop 17

    a = ["aaaa", "bbbb", "cccc"]
    do i = 1, 3
        call set_elem(a, i)
        if (a(i) /= "xy") error stop 11
        if (a(i)(3:4) /= "  ") error stop 12
    end do
    print *, "ok"
end program
