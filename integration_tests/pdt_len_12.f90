! Nested PDT components: an inner len equal to the outer len, equal to an
! expression (2*n), or constant; a kind+len inner type with the kind
! fixed and the len passed through; three-level pass-through where the
! innermost bound uses the passed len; an array of PDT components whose
! extent is the outer len; constant and run-time outer len values
! (7.5.4.1 C759, 9.4.2, 9.4.5).
module pdt_len_12_m
    implicit none
    type :: leaf(m)
        integer, len :: m
        integer :: v(m)
    end type

    type :: kleaf(k, m)
        integer, kind :: k
        integer, len :: m
        real(k) :: w(m)
    end type

    type :: node(n)
        integer, len :: n
        type(leaf(n)) :: same
        type(leaf(2*n)) :: twice
        type(leaf(3)) :: fixed
        type(kleaf(8, n)) :: kl
        type(leaf(4)) :: many(n)
    end type

    type :: level3(p)
        integer, len :: p
        real :: last(p + 1)
    end type
    type :: level2(q)
        integer, len :: q
        type(level3(q)) :: down
    end type
    type :: level1(r)
        integer, len :: r
        type(level2(r)) :: down
    end type

    integer :: runtime_n = 0
contains
    subroutine check(x, n)
        type(node(*)), intent(inout) :: x
        integer, intent(in) :: n
        integer :: i
        if (x%n /= n) error stop "x%n"
        if (x%same%m /= n .or. size(x%same%v) /= n) error stop "same"
        if (x%twice%m /= 2*n .or. size(x%twice%v) /= 2*n) error stop "twice"
        if (x%fixed%m /= 3 .or. size(x%fixed%v) /= 3) error stop "fixed"
        if (x%kl%k /= 8 .or. x%kl%m /= n) error stop "kl params"
        if (kind(x%kl%w) /= 8 .or. size(x%kl%w) /= n) error stop "kl%w"
        if (size(x%many) /= n) error stop "size(many)"
        if (x%many%m /= 4) error stop "many%m"
        do i = 1, n
            if (size(x%many(i)%v) /= 4) error stop "size(many(i)%v)"
            x%many(i)%v = i
        end do
        if (sum(x%many(n)%v) /= 4*n) error stop "many(n)%v"
        if (sum(x%many%v(2)) /= n*(n + 1)/2) error stop "many%v(2)"
        x%same%v = 1
        x%twice%v = 2
        x%fixed%v = 3
        x%kl%w = 0.5d0
        if (sum(x%same%v) + sum(x%twice%v) + sum(x%fixed%v) /= 5*n + 9) error stop "sums"
        if (sum(x%kl%w) /= 0.5d0*n) error stop "sum(kl%w)"
    end subroutine

    subroutine check_levels(x, r)
        type(level1(*)), intent(inout) :: x
        integer, intent(in) :: r
        if (x%r /= r) error stop "level1"
        if (x%down%q /= r) error stop "level2"
        if (x%down%down%p /= r) error stop "level3"
        if (size(x%down%down%last) /= r + 1) error stop "size(last)"
        x%down%down%last = 2.0
        if (sum(x%down%down%last) /= 2.0*(r + 1)) error stop "sum(last)"
    end subroutine

    subroutine runtime_case()
        type(node(runtime_n)) :: x
        type(level1(runtime_n + 2)) :: l
        call check(x, runtime_n)
        call check_levels(l, runtime_n + 2)
    end subroutine
end module

program pdt_len_12
    use pdt_len_12_m
    implicit none
    type(node(2)) :: a
    type(node(5)) :: b
    type(level1(3)) :: l3

    call check(a, 2)
    call check(b, 5)
    call check_levels(l3, 3)

    runtime_n = 3 + command_argument_count()
    call runtime_case()
    runtime_n = 1 + command_argument_count()
    call runtime_case()

    print *, "ok"
end program
