! Unlimited polymorphic entities holding len-parameterized objects, created
! by ALLOCATE with a type-spec, with SOURCE=, with MOLD=, and by intrinsic
! assignment; TYPE IS and CLASS IS guards that differ only in the kind
! parameter pick the right block, and the len values survive (9.7.1,
! 10.2.1.3, 11.1.11.2).
module pdt_len_70_m
    implicit none
    type :: cell(k, n)
        integer, kind :: k
        integer, len :: n
        integer(k) :: d(n)
    end type
contains
    integer function rt(n)
        integer, intent(in) :: n
        rt = n + command_argument_count()
    end function
    integer function which(x, n, s)
        class(*), intent(in) :: x
        integer, intent(out) :: n, s
        n = -1
        s = -1
        select type (x)
        type is (cell(4, *))
            which = 4
            n = x%n
            s = int(sum(x%d))
        type is (cell(8, *))
            which = 8
            n = x%n
            s = int(sum(x%d))
        class default
            which = 0
        end select
    end function
    integer function which_class(x)
        class(*), intent(in) :: x
        select type (x)
        class is (cell(8, *))
            which_class = 80 + x%n
        class is (cell(4, *))
            which_class = 40 + x%n
        class default
            which_class = 0
        end select
    end function
end module

program pdt_len_70
    use pdt_len_70_m
    implicit none
    class(*), allocatable :: u, v, w, z
    type(cell(8, :)), allocatable :: src
    integer :: n, s, m

    m = rt(3)
    allocate(cell(4, m) :: u)
    select type (u)
    type is (cell(4, *))
        u%d = 2
    end select
    if (which(u, n, s) /= 4 .or. n /= m .or. s /= 2*m) error stop "type-spec kind 4"
    if (which_class(u) /= 40 + m) error stop "class is kind 4"

    allocate(cell(8, m + 2) :: src)
    src%d = 5
    allocate(v, source=src)
    if (which(v, n, s) /= 8 .or. n /= m + 2 .or. s /= 5*(m + 2)) error stop "source kind 8"
    if (which_class(v) /= 80 + m + 2) error stop "class is kind 8"

    allocate(w, mold=src)
    select type (w)
    type is (cell(8, *))
        if (w%n /= m + 2 .or. size(w%d) /= m + 2) error stop "mold len"
    class default
        error stop "mold type"
    end select

    z = src
    if (which(z, n, s) /= 8 .or. n /= m + 2) error stop "assignment to class(*)"
    z = cell(4, 2)([1, 2])
    if (which(z, n, s) /= 4 .or. n /= 2 .or. s /= 3) error stop "reassignment changes kind and len"
    z = 1.5
    if (which(z, n, s) /= 0) error stop "intrinsic type in class(*)"
    print *, "ok"
end program
