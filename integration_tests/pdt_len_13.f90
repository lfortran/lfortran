! Len PDTs as allocatable and pointer components of non-parameterized
! containers (deferred-len allocatable component, constant-len pointer
! component), a recursive PDT with a pointer component of its own type
! with the same len, a procedure pointer component in a len PDT, and
! default initialization of pointer components (7.5.4.1 C749, 7.5.4.6,
! 9.7.1, 10.2.2).
module pdt_len_13_m
    implicit none
    type :: vec(n)
        integer, len :: n
        real :: a(n)
    end type

    type :: holder
        type(vec(:)), allocatable :: dyn
        type(vec(3)), pointer :: fixed => null()
        type(vec(:)), allocatable :: many(:)
        integer :: id = 0
    end type

    type :: node(n)
        integer, len :: n
        integer :: payload(n)
        type(node(n)), pointer :: next
        procedure(visit), pointer, nopass :: on_visit => null()
    end type

    abstract interface
        integer function visit(x)
            integer, intent(in) :: x
        end function
    end interface
contains
    integer function double_it(x)
        integer, intent(in) :: x
        double_it = 2*x
    end function
end module

program pdt_len_13
    use pdt_len_13_m
    implicit none
    type(holder) :: h
    type(vec(3)), target :: t3
    type(node(2)), target :: first, second, third
    type(node(2)), pointer :: p
    integer :: total, count

    if (allocated(h%dyn)) error stop "dyn initially unallocated"
    if (associated(h%fixed)) error stop "fixed initially disassociated"
    if (allocated(h%many)) error stop "many initially unallocated"

    allocate(vec(5) :: h%dyn)
    if (h%dyn%n /= 5 .or. size(h%dyn%a) /= 5) error stop "dyn after allocate"
    h%dyn%a = 1.0
    if (sum(h%dyn%a) /= 5.0) error stop "sum(dyn)"
    deallocate(h%dyn)
    allocate(vec(n=2) :: h%dyn)
    if (h%dyn%n /= 2 .or. size(h%dyn%a) /= 2) error stop "dyn after reallocate"

    allocate(vec(4) :: h%many(3))
    if (size(h%many) /= 3) error stop "size(many)"
    if (h%many(3)%n /= 4 .or. size(h%many(2)%a) /= 4) error stop "many elements"

    t3%a = [1.0, 2.0, 3.0]
    h%fixed => t3
    if (.not. associated(h%fixed, t3)) error stop "fixed associated"
    if (h%fixed%n /= 3) error stop "fixed%n"
    h%fixed%a(2) = 20.0
    if (t3%a(2) /= 20.0) error stop "write through pointer component"

    allocate(h%fixed)
    if (h%fixed%n /= 3 .or. size(h%fixed%a) /= 3) error stop "allocate fixed-len pointer"
    deallocate(h%fixed)

    first%payload = [1, 2]
    second%payload = [3, 4]
    third%payload = [5, 6]
    ! next depends on the len parameter n, so it cannot be default-initialized (C767).
    nullify(first%next, second%next, third%next)
    if (associated(first%on_visit)) error stop "on_visit initially disassociated"
    second%on_visit => double_it
    if (second%on_visit(21) /= 42) error stop "procedure pointer component"
    first%next => second
    second%next => third
    total = 0
    count = 0
    p => first
    do while (associated(p))
        if (p%n /= 2) error stop "p%n"
        total = total + sum(p%payload)
        count = count + 1
        p => p%next
    end do
    if (count /= 3) error stop "list length"
    if (total /= 21) error stop "list total"

    print *, "ok"
end program
