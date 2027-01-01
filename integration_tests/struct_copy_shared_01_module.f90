! The copies of `b_t` of module `struct_copy_01` and of `t` of module
! `struct_copy_01_b` must not be taken for each other in any object file.
module struct_copy_01
    implicit none
    type :: b_t
        integer, allocatable :: i(:)
    end type
end module

module struct_copy_01_b
    implicit none
    type :: t
        integer :: k = 0
        real(8), allocatable :: x(:)
        character(:), allocatable :: name
    end type
end module

module struct_copy_01_use
    use struct_copy_01, only: b_t
    use struct_copy_01_b, only: t
    implicit none
    type, private :: inner
        integer, allocatable :: n(:)
    end type
contains
    subroutine clone(from, to)
        class(*), intent(in) :: from
        class(*), allocatable, intent(out) :: to
        allocate(to, source=from)
    end subroutine

    integer function sum_of_copies() result(r)
        type(b_t) :: a, b
        type(t) :: c, d
        type(inner) :: e, f
        class(*), allocatable :: p
        a%i = [1, 2, 3]
        c = t(1, [10.0d0, 20.0d0], "abc")
        e%n = [100, 200]
        b = a
        d = c
        f = e
        a%i = 0
        c%x = 0
        e%n = 0
        r = sum(b%i) + int(sum(d%x)) + sum(f%n) + len(d%name)
        call clone(f, p)
        select type (p)
        type is (inner)
            r = r + sum(p%n)
        end select
    end function
end module
