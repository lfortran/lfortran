! Deferred lengths together with kind parameters: t(8,:) and t(k=4,n=:).
! ALLOCATE type-specs give the type parameters by keyword in any order, and
! a length parameter left out of the type-spec takes its default (7.5.9).
! A matrix type with kind k and length rows is allocated with keyword
! type parameters, then its component array is assigned.
module pdt_len_42_m
    use iso_fortran_env, only: real32, real64
    implicit none
    type :: kvec(k, n)
        integer, kind :: k = real32
        integer, len :: n
        real(k) :: v(n)
    end type
    type :: two(a, b)
        integer, len :: a
        integer, len :: b = 4
        integer :: p(a)
        integer :: q(b)
        character(len=a+b) :: s
    end type
    type :: t_matrix(k, rows)
        integer, kind :: k
        integer, len :: rows
        real(k) :: values(rows)
    end type
contains
    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function
end module

program pdt_len_42
    use pdt_len_42_m
    implicit none
    type(kvec(real64, :)), allocatable :: d
    type(kvec(k=real32, n=:)), allocatable :: s
    type(kvec(n=:)), allocatable :: def
    type(two(:, :)), allocatable :: w
    type(t_matrix(k=real32, rows=:)), allocatable :: m
    integer :: i, dims

    allocate(kvec(real64, rt(3)) :: d)
    if (d%k /= real64) error stop "d%k"
    if (d%n /= 3) error stop "d%n"
    if (kind(d%v) /= real64) error stop "kind(d%v)"
    d%v = 1.0_real64 / 3.0_real64
    if (abs(d%v(3) - 1.0_real64 / 3.0_real64) > 1.0e-15_real64) error stop "d%v precision"

    ! Keyword order differs from the type parameter order
    allocate(kvec(n=rt(6), k=real32) :: s)
    if (s%k /= real32 .or. s%n /= 6) error stop "s params"
    if (size(s%v) /= 6) error stop "size(s%v)"

    ! The kind takes its default
    allocate(kvec(n=2) :: def)
    if (def%k /= real32) error stop "def%k default"
    if (def%n /= 2) error stop "def%n"

    ! b is left out of the type-spec and takes its default of 4
    allocate(two(a=rt(2)) :: w)
    if (w%a /= 2 .or. w%b /= 4) error stop "w defaults"
    if (size(w%p) /= 2 .or. size(w%q) /= 4) error stop "w sizes"
    if (len(w%s) /= 6) error stop "len(w%s)"
    deallocate(w)
    allocate(two(b=rt(1), a=rt(5)) :: w)
    if (w%a /= 5 .or. w%b /= 1) error stop "w keyword order"
    if (len(w%s) /= 6 .or. size(w%q) /= 1) error stop "w sizes 2"

    dims = rt(4)
    allocate(t_matrix(k=real32, rows=dims) :: m)
    m%values = [(i * 1.0, i = 1, dims)]
    if (m%rows /= 4) error stop "m%rows"
    if (any(m%values /= [1.0, 2.0, 3.0, 4.0])) error stop "m%values"
    if (kind(m%values) /= real32) error stop "kind(m%values)"
    print *, "ok"
end program
