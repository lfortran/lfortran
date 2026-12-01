module select_type_73_m
    implicit none
    type :: t
        integer :: a = 0
    end type
    type :: box
        class(*), allocatable :: q(:)
    end type
contains
    integer function first_int(xs) result(r)
        class(*), intent(in) :: xs(:)
        r = -1
        select type (x => xs(1))
        type is (integer)
            r = x
        end select
    end function

    subroutine describe(xs, i, s)
        class(*), intent(in) :: xs(:)
        integer, intent(in) :: i
        character(len=*), intent(out) :: s
        select type (x => xs(i))
        type is (integer)
            write(s, '(a,i0)') 'int ', x
        type is (real)
            write(s, '(a,f3.1)') 'real ', x
        type is (character(*))
            s = 'char ' // x
        class is (t)
            write(s, '(a,i0)') 't ', x%a
        class default
            s = 'other'
        end select
    end subroutine
end module

program select_type_73
    use select_type_73_m
    implicit none
    character(len=20) :: s
    integer :: a(3), r
    class(*), allocatable :: q(:)
    type(box) :: b
    integer :: i

    r = -1
    call get([7, 8], r)
    if (r /= 7) error stop 1
    if (first_int([5, 6]) /= 5) error stop 2

    call describe([3, 4], 2, s)
    if (s /= 'int 4') error stop 3
    call describe([1.5, 2.5], 1, s)
    if (s /= 'real 1.5') error stop 4
    call describe(['ab', 'cd'], 2, s)
    if (s /= 'char cd') error stop 5
    call describe([t(5), t(6)], 2, s)
    if (s /= 't 6') error stop 6
    call describe([.true.], 1, s)
    if (s /= 'other') error stop 7

    a = [1, 2, 3]
    call set(a, 2)
    if (any(a /= [1, 42, 3])) error stop 8

    allocate(q(2), source=[7, 8])
    select type (e => q(2))
    type is (integer)
        if (e /= 8) error stop 9
    class default
        error stop 10
    end select

    allocate(b%q(3), source=[7, 8, 9])
    r = 0
    do i = 1, 3
        select type (e => b%q(i))
        type is (integer)
            r = r + e
        end select
    end do
    if (r /= 24) error stop 11
    print *, "ok"
contains
    subroutine get(xs, r)
        class(*), intent(in) :: xs(:)
        integer, intent(out) :: r
        select type (x => xs(1))
        type is (integer)
            r = x
        end select
    end subroutine

    subroutine set(xs, i)
        class(*), intent(inout) :: xs(:)
        integer, intent(in) :: i
        select type (x => xs(i))
        type is (integer)
            x = 42
        end select
    end subroutine
end program
