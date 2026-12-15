! Polymorphic allocatables with deferred lengths: class(t(n=:)) and
! class(t(k, :)) allocated with a type-spec of the declared type or of an
! extension (9.7.1.1, C938), and polymorphic intrinsic assignment, which
! gives the variable the dynamic type and length of the expression
! (10.2.1.3). The inquiry p%n names a parameter of the declared type (C923).
module pdt_len_59_m
    implicit none
    type :: base(k, n)
        integer, kind :: k = 4
        integer, len :: n
        integer(k) :: a(n)
    contains
        procedure :: total
    end type
    type, extends(base) :: ext(m)
        integer, len :: m
        character(len=m) :: s
    end type
contains
    integer function total(self)
        class(base(4, *)), intent(in) :: self
        total = int(sum(self%a))
    end function

    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function
end module

program pdt_len_59
    use pdt_len_59_m
    implicit none
    class(base(n=:)), allocatable :: p, q
    class(base(8, :)), allocatable :: w
    type(base(n=2)) :: b2
    type(ext(n=3, m=4)) :: e34

    allocate(base(n=rt(3)) :: p)
    if (p%n /= 3 .or. p%k /= 4) error stop "p params"
    if (.not. same_type_as(p, b2)) error stop "p dynamic type"
    p%a = [1, 2, 3]
    if (p%total() /= 6) error stop "p%total()"
    deallocate(p)

    allocate(ext(n=rt(2), m=rt(5)) :: p)
    if (p%n /= 2) error stop "p%n for ext"
    if (.not. same_type_as(p, e34)) error stop "p not ext"
    if (.not. extends_type_of(p, b2)) error stop "p does not extend base"
    p%a = [10, 20]
    if (p%total() /= 30) error stop "p%total() for ext"
    select type (p)
    type is (ext(n=*, m=*))
        p%s = "hello"
    end select

    allocate(base(8, rt(4)) :: w)
    if (w%k /= 8 .or. w%n /= 4) error stop "w params"
    if (kind(w%a) /= 8) error stop "kind(w%a)"

    ! Polymorphic assignment takes the dynamic type and length of the right side
    e34%a = [1, 1, 1]
    e34%s = "abcd"
    q = e34
    if (.not. same_type_as(q, e34)) error stop "q = e34 dynamic type"
    if (q%n /= 3 .or. q%total() /= 3) error stop "q = e34 values"
    b2%a = [5, 6]
    q = b2
    if (.not. same_type_as(q, b2)) error stop "q = b2 dynamic type"
    if (q%n /= 2 .or. q%total() /= 11) error stop "q = b2 values"

    ! SOURCE= from a polymorphic object copies the dynamic type and lengths
    deallocate(q)
    allocate(q, source=p)
    if (.not. same_type_as(q, e34)) error stop "q source dynamic type"
    if (q%n /= 2 .or. q%total() /= 30) error stop "q source values"
    print *, "ok"
end program
