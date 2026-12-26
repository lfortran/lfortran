! associated(p, target) with an array section as the target: true if the pointer
! has the same first element, shape and strides, and is not of size zero
module associated_section_01_mod
    implicit none

    type :: item
        integer :: n = 0
        real :: v(6) = 0
    end type

    type, extends(item) :: named_item
        character(3) :: name = "abc"
    end type

    type :: holder
        integer :: head = 0
        integer :: fixed(12) = 0
        integer, allocatable :: alloc(:)
        integer, pointer :: view(:) => null()
    end type

contains

    subroutine check(actual, expected)
        logical, intent(in) :: actual, expected
        if (actual .neqv. expected) error stop
    end subroutine

    subroutine rank_one(i, k)
        integer, intent(in) :: i, k
        integer, target :: a(12), b(12)
        integer, pointer :: p(:), q(:)
        integer :: n
        a = 1
        b = 1
        p => a(2:4)
        call check(associated(p, a(2:4)), .true.)
        call check(associated(p, a(i:i+2)), .true.)
        call check(associated(p, a(2:5)), .false.)
        call check(associated(p, a(2:3)), .false.)
        call check(associated(p, a(3:5)), .false.)
        call check(associated(p, a(2:6:2)), .false.)
        call check(associated(p, a(4:2:-1)), .false.)
        call check(associated(p, b(2:4)), .false.)

        p => a(i::k)
        call check(associated(p, a(i::k)), .true.)
        call check(associated(p, a(2:11:3)), .true.)
        call check(associated(p, a(2:12:3)), .true.)
        call check(associated(p, a(2::4)), .false.)
        call check(associated(p, a(2:9:3)), .false.)
        call check(associated(p, a(2:5)), .false.)

        ! the lower bounds do not matter
        p(-3:) => a(i::k)
        call check(associated(p, a(i::k)), .true.)

        p => a(11:2:-k)
        call check(associated(p, a(11:2:-3)), .true.)
        call check(associated(p, a(11:1:-3)), .true.)
        call check(associated(p, a(11:2:-2)), .false.)
        call check(associated(p, a(2:11:3)), .false.)

        ! the stride of one element does not matter
        p => a(5:5)
        call check(associated(p, a(5:5)), .true.)
        call check(associated(p, a(5:6:k)), .true.)
        call check(associated(p, a(5:4:-1)), .false.)
        call check(associated(p, a(5:5:-1)), .true.)

        ! an array of size zero is not associated
        p => a(5:4)
        call check(associated(p, a(5:4)), .false.)
        call check(associated(p, a(i+3:i+2)), .false.)

        nullify(p)
        call check(associated(p, a(2:4)), .false.)

        ! a section of a pointer and of a pointer with a stride
        q => a(1::2)
        p => q(2::2)
        call check(associated(p, q(2::2)), .true.)
        call check(associated(p, a(3::4)), .true.)
        call check(associated(p, a(3::2)), .false.)
        call check(associated(p, q), .false.)
        q => p
        call check(associated(p, q), .true.)
        call check(associated(p, q(:)), .true.)

        ! in a condition of a loop
        n = 1
        p => a(4:6)
        do while (.not. associated(p, a(n:n+2)))
            n = n + 1
        end do
        if (n /= 4) error stop

        ! nothing is copied: the target is changed through the pointer
        p = 7
        if (associated(p, a(4:6)) .and. sum(a) == 30) then
            a(4) = 8
        else
            error stop
        end if
        if (p(1) /= 8) error stop
    end subroutine

    subroutine rank_two(j)
        integer, intent(in) :: j
        integer, target :: m(4, 5)
        integer, pointer :: p(:), r(:, :)
        m = 0
        p => m(:, j)
        call check(associated(p, m(:, j)), .true.)
        call check(associated(p, m(1:4, 3)), .true.)
        call check(associated(p, m(:, j+1)), .false.)
        call check(associated(p, m(1:3, j)), .false.)
        p => m(j, :)
        call check(associated(p, m(j, :)), .true.)
        call check(associated(p, m(3, 1:5)), .true.)
        call check(associated(p, m(3, 1:4)), .false.)
        call check(associated(p, m(2, :)), .false.)
        r => m(2:4:2, 2:4)
        call check(associated(r, m(2:4:2, 2:4)), .true.)
        call check(associated(r, m(2:3, 2:4)), .false.)
        call check(associated(r, m(2:4:2, 2:3)), .false.)
        call check(associated(r, m(2:4:2, 2:5)), .false.)
        r => m(1:1, 2:4)
        call check(associated(r, m(1:1, 2:4)), .true.)
        call check(associated(r, m(1:2:2, 2:4)), .true.)
    end subroutine

    subroutine dummies(x, y, n, z, i, k)
        integer, intent(in) :: n, i, k
        integer, target :: x(:), y(n), z(*)
        integer, pointer :: p(:)
        p => x(i::k)
        call check(associated(p, x(i::k)), .true.)
        call check(associated(p, x(i::k+1)), .false.)
        p => y(i::k)
        call check(associated(p, y(i::k)), .true.)
        call check(associated(p, y(i::k+1)), .false.)
        p => z(i:n:k)
        call check(associated(p, z(i:n:k)), .true.)
        call check(associated(p, z(i:n:k+1)), .false.)
    end subroutine

    subroutine components(i, k)
        integer, intent(in) :: i, k
        type(holder), target :: h
        type(holder), pointer :: hp
        integer, target :: t(12)
        integer, pointer :: p(:)
        allocate(h%alloc(12))
        h%view => t
        hp => h
        p => h%fixed(i::k)
        call check(associated(p, h%fixed(i::k)), .true.)
        call check(associated(p, hp%fixed(i::k)), .true.)
        call check(associated(p, h%fixed(i:8:k)), .false.)
        p => h%alloc(i::k)
        call check(associated(p, h%alloc(i::k)), .true.)
        call check(associated(p, h%alloc(i::k+1)), .false.)
        h%view => t(12:1:-1)
        p => h%view(i::k)
        call check(associated(p, h%view(i::k)), .true.)
        call check(associated(p, t(11:1:-3)), .true.)
        call check(associated(p, h%view(i::k+1)), .false.)
        hp%view => t(i::k)
        call check(associated(hp%view, t(i::k)), .true.)
        call check(associated(hp%view, t(i::k+1)), .false.)
    end subroutine

    subroutine allocatables(i, k)
        integer, intent(in) :: i, k
        integer, allocatable, target :: a(:)
        integer, pointer :: p(:)
        allocate(a(-2:9))
        p => a(i::k)
        call check(associated(p, a(i::k)), .true.)
        call check(associated(p, a(i::k+1)), .false.)
        p => a
        call check(associated(p, a), .true.)
        call check(associated(p, a(:)), .true.)
        call check(associated(p, a(-2:9)), .true.)
        call check(associated(p, a(-2:8)), .false.)
    end subroutine

    subroutine other_types(i, k)
        integer, intent(in) :: i, k
        character(4), target :: c(12), c2(12)
        character(4), pointer :: cp(:)
        character(:), pointer :: dp(:)
        character(0), target :: e(12)
        character(0), pointer :: ep(:)
        type(item), target :: s(12)
        type(item), pointer :: sp(:)
        real, pointer :: v(:)
        complex(8), target :: z(12)
        complex(8), pointer :: zp(:)
        c = "text"
        c2 = "text"
        cp => c(i::k)
        call check(associated(cp, c(i::k)), .true.)
        call check(associated(cp, c(i::k+1)), .false.)
        call check(associated(cp, c(i:8:k)), .false.)
        call check(associated(cp, c2(i::k)), .false.)
        dp => c(i::k)
        call check(associated(dp, c(i::k)), .true.)
        call check(associated(dp, cp), .true.)
        ep => e(i::k)
        call check(associated(ep, e(i::k)), .false.)
        sp => s(i::k)
        call check(associated(sp, s(i::k)), .true.)
        call check(associated(sp, s(i::k+1)), .false.)
        v => s(i)%v(2::2)
        call check(associated(v, s(i)%v(2::2)), .true.)
        call check(associated(v, s(i+1)%v(2::2)), .false.)
        call check(associated(v, s(i)%v(2:4)), .false.)
        zp => z(i::k)
        call check(associated(zp, z(i::k)), .true.)
        call check(associated(zp, z(i+1::k)), .false.)
    end subroutine

    subroutine polymorphic(i, k)
        integer, intent(in) :: i, k
        class(item), allocatable, target :: a(:)
        type(named_item), target :: b(12)
        class(item), pointer :: p(:)
        allocate(named_item :: a(12))
        p => a(i::k)
        call check(associated(p, a(i::k)), .true.)
        call check(associated(p, a(i::k+1)), .false.)
        call check(associated(p, a(i+1::k)), .false.)
        call check(associated(p, b(i::k)), .false.)
    end subroutine

end module

program associated_section_01
    use associated_section_01_mod
    implicit none
    integer, target :: x(24), y(12), z(12)
    call rank_one(2, 3)
    call rank_two(3)
    call dummies(x(1::2), y, 12, z, 2, 3)
    call components(2, 3)
    call allocatables(1, 3)
    call other_types(2, 3)
    call polymorphic(2, 3)
    print *, "ok"
end program
