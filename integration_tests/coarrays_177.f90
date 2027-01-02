! Coindexed actual arguments of character and derived type, of INTENT(OUT)
! dummies. They are not read before the call if the dummy takes all of them
! and nothing looks at their old value on entry; the temporary passed instead
! is default initialized. (That the read is omitted is checked by the
! reference test coarray_intent_out_01.)
module coarrays_177_m
    implicit none
    type :: base
        integer :: k = 7
        integer :: l
    end type
    type, extends(base) :: ext
        real :: z(2) = [1.5, 2.5]
    end type
    type :: nest
        type(base) :: b(2)
        logical :: q
    end type
    type :: fin
        integer :: id = 0
    contains
        final :: finalize
    end type
    integer :: finalized = -1
contains
    subroutine finalize(x)
        type(fin), intent(inout) :: x
        finalized = x%id
    end subroutine

    subroutine set_len(c)
        character(len=*), intent(out) :: c
        if (len(c) /= 4) error stop 20
        c = "wxyz"
    end subroutine

    subroutine set_four(c)
        character(len=4), intent(out) :: c
        c = "pq"
    end subroutine

    subroutine set_strings(c)
        character(len=*), intent(out) :: c(:)
        if (len(c) /= 4 .or. size(c) /= 2) error stop 21
        c = ["abcd", "efgh"]
    end subroutine

    subroutine set_base(v, n)
        type(base), intent(out) :: v
        integer, intent(in) :: n
        if (v%k /= 7) error stop 22
        v%k = v%k + n
        v%l = n
    end subroutine

    subroutine set_bases(v)
        type(base), intent(out) :: v(:)
        if (any(v%k /= 7)) error stop 23
        v%l = 5
    end subroutine

    subroutine set_two(v)
        type(base), intent(out) :: v(2)
        v%l = 6
    end subroutine

    subroutine set_class(v)
        class(base), intent(out) :: v
        v%l = 8
    end subroutine

    subroutine set_nest(v)
        type(nest), intent(out) :: v
        v%b%l = 9
        v%q = .true.
    end subroutine

    elemental subroutine set_each(v)
        type(base), intent(out) :: v
        v%l = 10
    end subroutine

    subroutine set_fin(v)
        type(fin), intent(out) :: v
        v%id = 11
    end subroutine
end module

program coarrays_177
    use coarrays_177_m
    implicit none
    character(len=4) :: s(4)[*]
    type(base) :: a(3)[*], b(3)[*], c(3)[*], d[*]
    type(ext) :: e[*]
    type(nest) :: f[*]
    type(fin) :: g[*]
    integer :: n, i
    n = num_images()
    s = "----"
    a%k = 99; a%l = 99
    b%k = 99; b%l = 99
    c%k = 99; c%l = 99
    d%k = 99; d%l = 99
    e%k = 99; e%l = 99; e%z = 99
    f%b%k = 99; f%b%l = 99; f%q = .false.
    g%id = 42
    sync all
    if (this_image() == 1) then
        call set_len(s(1)[n])
        call set_four(s(2)[n])
        call set_strings(s(3:4)[n])
        ! The temporary is initialized again for every call
        do i = 1, 3
            call set_base(d[n], i)
        end do
        call set_bases(a(1:2)[n])
        call set_two(b(:)[n])
        call set_each(c(2:3)[n])
        call set_class(e[n])
        call set_nest(f[n])
        ! Finalized on entry with the old value
        call set_fin(g[n])
        if (finalized /= 42) error stop 1
    end if
    sync all
    if (this_image() == n) then
        if (any(s /= ["wxyz", "pq  ", "abcd", "efgh"])) error stop 2
        if (any(a%k /= [7, 7, 99]) .or. any(a%l /= [5, 5, 99])) error stop 3
        if (any(b%k /= [7, 7, 99]) .or. any(b%l /= [6, 6, 99])) error stop 4
        if (any(c%k /= [99, 7, 7]) .or. any(c%l /= [99, 10, 10])) error stop 5
        if (d%k /= 10 .or. d%l /= 3) error stop 6
        if (e%k /= 7 .or. e%l /= 8) error stop 7
        if (any(e%z /= [1.5, 2.5])) error stop 8
        if (any(f%b%k /= 7) .or. any(f%b%l /= 9) .or. .not. f%q) error stop 9
        if (g%id /= 11) error stop 10
    end if
    sync all
    if (this_image() == 1) print *, "ok"
end program
