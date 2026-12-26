! A section in the input list of an unformatted or a list-directed READ whose
! bounds use a value that an earlier item of the same statement reads
module read_section_bounds_01_m
implicit none
type :: list_t
    integer :: n
    integer :: v(4)
end type
contains
    subroutine read_assumed_shape(u, n, a)
        integer, intent(in) :: u
        integer, intent(inout) :: n
        integer, intent(inout) :: a(:)
        read(u) n, a(1:n)
    end subroutine
    subroutine read_explicit_shape(u, n, m, a)
        integer, intent(in) :: u, m
        integer, intent(inout) :: n
        real(8), intent(inout) :: a(0:m)
        read(u) n, a(0:n)
    end subroutine
end module

program read_section_bounds_01
use read_section_bounds_01_m
implicit none
call unformatted()
call list_directed()
call internal()
call failed_items()
call loop_variable()
call shared_storage()
call parts()
call item_before_loop()
contains

    subroutine unformatted()
        integer :: u, n, k, i, a(4), m(3,3), many(2), c(4,2)
        integer, target :: t(6)
        integer, pointer :: p(:)
        integer(8) :: n8
        integer, allocatable :: b(:)
        real(8) :: x(0:3)
        logical :: l(4)
        character(2) :: s(3)
        complex :: z(3)
        type(list_t) :: q, r(2)

        open(newunit=u, status="scratch", form="unformatted")
        write(u) 2, 5, 6
        write(u) 2, 1, 2, 3, 4, 5, 6
        write(u) 3, 31, 32, 33
        write(u) 2, 3, 21, 22, 23
        write(u) 3_8, 7, 8, 9
        write(u) 2, 61, 62
        write(u) 2, 41, 42
        write(u) 2, 1.5d0, 2.5d0, 3.5d0
        write(u) 3, .true., .false., .true.
        write(u) 2, "ab", "cd"
        write(u) 2, (1., 2.), (3., 4.)
        write(u) 0
        write(u) 2, 71, 72, 73
        write(u) 1, 2, 3, 81, 82, 83, 84
        write(u) 2, 11, 12, 3, 21, 22, 23
        write(u) 2, 91, 92
        rewind(u)

        n = 1; a = 0
        read(u) n, a(1:n)
        if (n /= 2 .or. any(a /= [5, 6, 0, 0])) error stop
        n = 1; m = 0
        read(u) n, m(:, 1:n)
        if (any(m /= reshape([1, 2, 3, 4, 5, 6, 0, 0, 0], [3, 3]))) error stop
        q%n = 1; q%v = 0
        read(u) q%n, q%v(:q%n)
        if (q%n /= 3 .or. any(q%v /= [31, 32, 33, 0])) error stop
        n = 4; k = 4; a = 0
        read(u) n, k, a(n:k + 1)
        if (n /= 2 .or. k /= 3 .or. any(a /= [0, 21, 22, 23])) error stop
        n8 = 1; allocate(b(4)); b = 0
        read(u) n8, b(5 - n8:)
        if (n8 /= 3 .or. any(b /= [0, 7, 8, 9])) error stop
        t = 0; p => t(2:6:2); n = 1
        read(u) n, p(1:n)
        if (any(t /= [0, 61, 0, 62, 0, 0])) error stop
        t = 0; n = 1
        call read_assumed_shape(u, n, t(6:1:-2))
        if (any(t /= [0, 0, 0, 42, 0, 41])) error stop
        x = 0; n = 0
        call read_explicit_shape(u, n, 3, x)
        if (any(x /= [1.5d0, 2.5d0, 3.5d0, 0d0])) error stop
        l = .false.; n = 1
        read(u) n, l(1:n)
        if (any(l .neqv. [.true., .false., .true., .false.])) error stop
        s = "--"; n = 1
        read(u) n, s(2:n + 1)
        if (s(1) /= "--" .or. s(2) /= "ab" .or. s(3) /= "cd") error stop
        z = 0; n = 1
        read(u) n, z(1:n)
        if (any(z /= [(1., 2.), (3., 4.), (0., 0.)])) error stop
        a = 7; n = 4
        read(u) n, a(1:n)
        if (n /= 0 .or. any(a /= 7)) error stop
        ! a component of an element that is selected by an earlier item
        r(1)%v = 0; r(2)%v = 0; n = 1
        read(u) n, r(n)%v(2:4)
        if (any(r(1)%v /= 0) .or. any(r(2)%v /= [0, 71, 72, 73])) error stop
        ! the bounds are elements of the same array, and a loop variable
        a = 0; i = 9
        read(u) (a(i), i=1,3), c(1:a(2), 1:a(2))
        if (any(a /= [1, 2, 3, 0]) .or. i /= 4) error stop
        if (any(c(1:2,:) /= reshape([81, 82, 83, 84], [2, 2]))) error stop
        c = 0; many = 1
        read(u) (many(i), c(1:many(i), i), i=1,2)
        if (any(c /= reshape([11, 12, 0, 0, 21, 22, 23, 0], [4, 2]))) error stop
        ! a stride
        n = 1; a = 0
        read(u) n, a(1:4:n)
        if (any(a /= [91, 0, 92, 0])) error stop
        close(u)
    end subroutine

    subroutine list_directed()
        integer :: u, n, k, a(4)
        real :: x(3)
        character(3) :: s(2)
        open(newunit=u, status="scratch")
        write(u, "(a)") "2 31 32", "2 41 42 43 44", "3 4 5 6 7", "2 1.5", "2.5", "2 abc de"
        rewind(u)
        n = 1; a = 0
        read(u, *) n, a(1:n)
        if (any(a /= [31, 32, 0, 0])) error stop
        n = 1; a = 0
        read(u, *) n, a(4:5 - n:-1), k
        if (any(a /= [0, 0, 42, 41]) .or. k /= 43) error stop
        a = [1, 1, 0, 0]
        read(u, *) a(1:2), a(a(1):a(2)), k
        if (any(a /= [3, 4, 5, 6]) .or. k /= 7) error stop
        n = 1; x = 0
        read(u, *) n, x(1:n)
        if (any(x /= [1.5, 2.5, 0.])) error stop
        n = 1; s = "--"
        read(u, *) n, s(1:n)
        if (s(1) /= "abc" .or. s(2) /= "de") error stop
        close(u)
    end subroutine

    subroutine internal()
        integer :: n, a(4)
        character(20) :: line
        real(8) :: x(2)
        line = "3 11 12 13 14"
        n = 1; a = 0
        read(line, *) n, a(1:n)
        if (any(a /= [11, 12, 13, 0])) error stop
        line = "2 1.25 2.25"
        n = 1; x = 0
        read(line, *) n, x(:n)
        if (any(x /= [1.25d0, 2.25d0])) error stop
    end subroutine

    ! The bounds are not checked when the item that gives them was not read
    subroutine failed_items()
        integer :: u, n, a(4), stat
        open(newunit=u, status="scratch")
        write(u, "(a)") "x 1 2"
        rewind(u)
        n = 100; a = 3
        read(u, *, iostat=stat) n, a(1:n)
        if (stat <= 0) error stop
        read(u, *, iostat=stat) n, a(1:n)
        if (stat >= 0) error stop
        if (any(a /= 3)) error stop
        close(u)
    end subroutine

    ! A later item uses the value that a loop variable has after its loop
    subroutine loop_variable()
        integer :: u, i, a(4), b(4), c(2)
        open(newunit=u, status="scratch", form="unformatted")
        write(u) 1, 2, 3, 4, 5
        write(u) 1, 2, 9
        write(u) 1, 2, 9
        rewind(u)
        a = 0; b = 0; i = 1
        read(u) (a(i), i=1,2), b(1:i)
        if (any(a /= [1, 2, 0, 0]) .or. any(b /= [3, 4, 5, 0]) .or. i /= 3) error stop
        a = 0; b = 0; i = 1
        read(u) (a(i), i=1,2), b(i)
        if (any(a /= [1, 2, 0, 0]) .or. any(b /= [0, 0, 9, 0]) .or. i /= 3) error stop
        a = [1, 2, 3, 4]; b = 0; i = 1
        read(u) (c(i), i=1,2), b(count(a < i))
        if (any(b /= [0, 9, 0, 0])) error stop
        close(u)
    end subroutine

    ! The bound shares its storage with the item that defines it
    subroutine shared_storage()
        integer :: u, i, n, m, a(4)
        integer, target :: t
        integer, pointer :: q
        equivalence (n, m)
        open(newunit=u, status="scratch", form="unformatted")
        do i = 1, 3
            write(u) 2, 7, 8
        end do
        rewind(u)
        m = 1; a = 0
        read(u) n, a(1:m)
        if (any(a /= [7, 8, 0, 0])) error stop
        q => t
        t = 1; a = 0
        read(u) q, a(1:t)
        if (any(a /= [7, 8, 0, 0])) error stop
        t = 1; a = 0
        read(u) t, a(1:q)
        if (any(a /= [7, 8, 0, 0])) error stop
        close(u)
    end subroutine

    ! Sections of a derived type, parts of complex numbers
    subroutine parts()
        type :: point_t
            integer :: i
            real :: x(2)
        end type
        type(point_t) :: p(3)
        integer :: u, i, n, m(3,3), rows(2)
        complex :: z(3)
        open(newunit=u, status="scratch", form="unformatted")
        write(u) 2, 1, 1.5, 2.5, 2, 3.5, 4.5
        write(u) 2, 1., 2.
        write(u) 2, 1, 2, 3, 4
        rewind(u)
        do i = 1, 3
            p(i)%i = 0; p(i)%x = 0
        end do
        n = 1
        read(u) n, p(1:n)
        if (p(1)%i /= 1 .or. p(2)%i /= 2 .or. p(3)%i /= 0) error stop
        if (any(p(1)%x /= [1.5, 2.5]) .or. any(p(2)%x /= [3.5, 4.5])) error stop
        z = (0., 5.); n = 1
        read(u) n, z(1:n)%re
        if (any(z /= [(1., 5.), (2., 5.), (0., 5.)])) error stop
        m = 0; n = 1; rows = [3, 1]
        read(u) n, m(rows, 1:n)
        if (any(m /= reshape([2, 0, 1, 4, 0, 3, 0, 0, 0], [3, 3]))) error stop
        close(u)
    end subroutine

    ! An item before a loop uses the old value of the loop variable
    subroutine item_before_loop()
        integer :: u, i, a(4)
        character(4) :: s(2), line
        open(newunit=u, status="scratch", form="unformatted")
        write(u) 7, "ab", "cd"
        rewind(u)
        i = 2; a = 0; s = "----"
        read(u) a(i), (s(i)(1:2), i=1,2)
        if (any(a /= [0, 7, 0, 0]) .or. any(s /= ["ab--", "cd--"]) .or. i /= 3) error stop
        close(u)
        i = 1; a = 0; line = "8 xy"; s = "----"
        read(line, *) a(1:i), (s(i)(2:3), i=2,2)
        if (any(a /= [8, 0, 0, 0]) .or. any(s /= ["----", "-xy-"]) .or. i /= 3) error stop
    end subroutine
end program
