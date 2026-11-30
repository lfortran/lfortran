! Type parameter order: type-param-def-stmts in a different order than the
! derived-type-stmt list, positional and keyword values in any order, and
! the order of an extended type that adds kind and len parameters
! (7.5.3.2 incl. its NOTE, 7.5.9).
module pdt_len_03_m
    implicit none
    type :: t(a, b, c)
        integer, len :: c
        integer, kind :: a
        integer, len :: b
        integer(a) :: x(b)
        character(len=c) :: s
    end type

    type :: t1(k1, k2)
        integer, kind :: k1, k2
        real(k1) :: a(k2)
    end type

    type, extends(t1) :: t2(k3, n)
        integer, kind :: k3
        integer, len :: n
        logical(k3) :: flag
        integer :: extra(n)
    end type
end module

program pdt_len_03
    use pdt_len_03_m
    implicit none
    type(t(8, 3, 5)) :: p
    type(t(c=5, b=3, a=8)) :: q
    type(t(8, c=2, b=4)) :: r
    type(t2(4, 2, 1, 6)) :: e
    type(t2(n=3, k3=4, k2=5, k1=8)) :: f

    if (p%a /= 8 .or. p%b /= 3 .or. p%c /= 5) error stop "p params"
    if (kind(p%x) /= 8 .or. size(p%x) /= 3) error stop "p components"
    if (q%a /= 8 .or. q%b /= 3 .or. q%c /= 5) error stop "q params"
    if (kind(q%x) /= 8 .or. size(q%x) /= 3) error stop "q components"
    if (r%a /= 8 .or. r%b /= 4 .or. r%c /= 2) error stop "r params"
    if (size(r%x) /= 4) error stop "r components"

    ! The character lengths come from the parameter c (checked by truncation).
    p%s = "abcdefgh"
    q%s = "abcdefgh"
    r%s = "abcdefgh"
    if (p%s /= "abcde" .or. q%s /= "abcde" .or. r%s /= "ab") error stop "character lengths"

    p%x = [1_8, 2_8, 3_8]
    q%x = p%x
    if (any(q%x /= [1_8, 2_8, 3_8])) error stop "q%x"

    if (e%k1 /= 4 .or. e%k2 /= 2 .or. e%k3 /= 1 .or. e%n /= 6) error stop "e params"
    if (kind(e%a) /= 4 .or. size(e%a) /= 2) error stop "e%a"
    if (kind(e%flag) /= 1) error stop "kind(e%flag)"
    if (size(e%extra) /= 6) error stop "size(e%extra)"
    if (e%t1%k1 /= 4 .or. e%t1%k2 /= 2) error stop "e%t1 params"
    if (size(e%t1%a) /= 2) error stop "size(e%t1%a)"

    if (f%k1 /= 8 .or. f%k2 /= 5 .or. f%k3 /= 4 .or. f%n /= 3) error stop "f params"
    if (kind(f%a) /= 8 .or. size(f%a) /= 5) error stop "f%a"
    if (kind(f%flag) /= 4 .or. size(f%extra) /= 3) error stop "f components"

    f%a = 1.5_8
    f%flag = .true.
    f%extra = [7, 8, 9]
    if (any(f%t1%a /= 1.5_8)) error stop "f%t1%a"
    if (.not. f%flag) error stop "f%flag"
    if (sum(f%extra) /= 24) error stop "f%extra"

    print *, "ok"
end program
