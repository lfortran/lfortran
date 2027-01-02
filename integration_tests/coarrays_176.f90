! A coindexed actual argument of an INTENT(OUT) dummy is not read before the
! call, unless part of it is not associated with the dummy: what the procedure
! does not define must keep its value. (That the read is omitted is checked by
! the reference test coarray_intent_out_01.)
module coarrays_176_m
    implicit none
    type :: t
        integer :: k = 7
    contains
        procedure :: bound
        procedure, pass(self) :: bound_last
    end type
contains
    subroutine set(v)
        integer, intent(out) :: v
        v = 1
    end subroutine

    subroutine add(v)
        integer, intent(inout) :: v
        v = v + 1
    end subroutine

    subroutine set_shape(v)
        integer, intent(out) :: v(:)
        v = 2
    end subroutine

    subroutine set_two(v)
        integer, intent(out) :: v(2)
        v = 3
    end subroutine

    subroutine set_chars(c)
        character(len=4), intent(out) :: c
        c = "wxyz"
    end subroutine

    elemental subroutine set_each(v)
        integer, intent(out) :: v
        v = 4
    end subroutine

    integer function take(v)
        integer, intent(out) :: v
        v = 5
        take = 6
    end function

    subroutine set_default(v)
        type(t), intent(out) :: v
    end subroutine

    subroutine bound(self, a, b)
        class(t), intent(in) :: self
        integer, intent(inout) :: a
        integer, intent(out) :: b
        a = a + self%k
        b = self%k
    end subroutine

    subroutine bound_last(a, b, self)
        integer, intent(out) :: a
        integer, intent(inout) :: b
        class(t), intent(in) :: self
        a = self%k
        b = b + self%k
    end subroutine
end module

program coarrays_176
    use coarrays_176_m
    implicit none
    integer :: s(8)[*], a(4)[*], b(4)[*], c(4)[*], n
    character(len=4) :: str[*]
    type(t) :: d[*], obj
    n = num_images()
    s = 99
    a = 99
    b = 99
    c = 99
    str = "abcd"
    d%k = 99
    sync all
    if (this_image() == 1) then
        call set(s(1)[n])
        call add(s(2)[n])
        call set_shape(a(::2)[n])
        call set_two(b(:)[n])
        call set_chars(str[n])
        call set_each(c(2:3)[n])
        if (take(s(3)[n]) /= 6) error stop 1
        call set_default(d[n])
        call obj%bound(s(5)[n], s(6)[n])
        call obj%bound_last(s(7)[n], s(8)[n])
    end if
    sync all
    if (this_image() == n) then
        if (any(s /= [1, 100, 5, 99, 106, 7, 7, 106])) error stop 2
        if (any(a /= [2, 99, 2, 99])) error stop 3
        if (any(b /= [3, 3, 99, 99])) error stop 4
        if (any(c /= [99, 4, 4, 99])) error stop 5
        if (str /= "wxyz") error stop 6
        if (d%k /= 7) error stop 7
    end if
    sync all
    if (this_image() == 1) print *, "ok"
end program
