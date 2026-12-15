! Unusual declarations: a type whose only content is its len parameter
! (including a zero value), a len parameter named like a kind ("k"),
! and type parameters named "kind" and "len", whose inquiries x%kind and
! x%len are type parameter inquiries (7.5.3.1, 9.4.5, C.3.5).
module pdt_len_07_m
    implicit none
    type :: only_len(n)
        integer, len :: n
    end type

    type :: kname(k)
        integer, len :: k
        integer :: v(k)
    end type

    type :: named(kind, len)
        integer, kind :: kind
        integer, len :: len
        real(kind) :: x(len)
        character(len=len) :: s
    end type
contains
    integer function only_len_value(o)
        type(only_len(*)), intent(in) :: o
        only_len_value = o%n
    end function

    integer function kname_sum(x)
        type(kname(*)), intent(in) :: x
        kname_sum = sum(x%v)
    end function
end module

program pdt_len_07
    use pdt_len_07_m
    implicit none
    type(only_len(6)) :: o
    type(only_len(0)) :: o0
    type(only_len(n=3)) :: oa(4)
    type(kname(k=4)) :: kn
    type(kname(2)) :: kn2
    type(named(kind(0.0d0), 3)) :: nm
    type(named(len=2, kind=kind(0.0))) :: nm2
    integer :: i

    if (o%n /= 6) error stop "o%n"
    if (o0%n /= 0) error stop "o0%n"
    if (oa(1)%n /= 3 .or. oa(4)%n /= 3) error stop "oa(i)%n"
    if (size(oa) /= 4) error stop "size(oa)"
    if (only_len_value(o) /= 6) error stop "only_len_value(o)"
    if (only_len_value(o0) /= 0) error stop "only_len_value(o0)"
    if (only_len_value(oa(2)) /= 3) error stop "only_len_value(oa(2))"

    if (kn%k /= 4 .or. size(kn%v) /= 4) error stop "kname"
    if (kn2%k /= 2 .or. size(kn2%v) /= 2) error stop "kname 2"
    do i = 1, kn%k
        kn%v(i) = 10*i
    end do
    kn2%v = [5, 6]
    if (kname_sum(kn) /= 100) error stop "kname_sum(kn)"
    if (kname_sum(kn2) /= 11) error stop "kname_sum(kn2)"

    if (nm%kind /= kind(0.0d0)) error stop "nm%kind"
    if (nm%len /= 3) error stop "nm%len"
    if (kind(nm%x) /= kind(0.0d0) .or. size(nm%x) /= 3) error stop "nm%x"
    if (nm2%kind /= kind(0.0) .or. nm2%len /= 2) error stop "nm2 params"
    if (kind(nm2%x) /= kind(0.0) .or. size(nm2%x) /= 2) error stop "nm2%x"
    nm%x = 0.5d0
    if (sum(nm%x) /= 1.5d0) error stop "sum(nm%x)"

    print *, "ok"
end program
