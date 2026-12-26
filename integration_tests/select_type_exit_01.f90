module select_type_exit_01_m
    ! EXIT with the name of a SELECT TYPE construct
    implicit none
    type :: shape_t
        integer :: id = 0
    end type
    type, extends(shape_t) :: circle_t
        real :: r = 0
    end type
    type :: holder_t
        class(*), allocatable :: v
    end type
contains
    integer function code(h, limit) result(n)
        type(holder_t), intent(inout) :: h
        integer, intent(in) :: limit
        integer :: i
        n = 0
        kind_of: select type (v => h%v)
        type is (integer)
            n = 1
            if (v > limit) exit kind_of
            v = v + 10
            n = 2
        type is (character(*))
            n = 3
            do i = 1, len(v)
                if (v(i:i) == "x") EXIT Kind_Of
                n = n + 1
            end do
            n = -n
        class is (shape_t)
            block
                integer, allocatable :: w(:)
                allocate(w(3), source=v%id)
                n = sum(w)
                if (n > limit) exit kind_of
            end block
            n = n + 100
        class default
            n = 5
            if (limit > 0) exit kind_of
            n = 6
        end select kind_of
        n = 2*n
    end function

    ! the construct is in a loop and contains one, and both are left by name
    integer function nested(items) result(n)
        type(holder_t), intent(in) :: items(:)
        integer :: i, j
        n = 0
        outer: do i = 1, size(items)
            st: select type (v => items(i)%v)
            type is (integer)
                inner: do j = 1, 5
                    if (j == v) exit inner
                    if (v < 0) exit st
                    if (v > 5) exit outer
                    if (v == 0) cycle outer
                    n = n + 1
                end do inner
                n = n + 100
            type is (real)
                in: select type (w => items(1)%v)
                type is (integer)
                    if (v > 1.5) exit st
                    if (v > 0.5) exit in
                    n = n + 10000
                end select in
                n = n + 20000
            end select st
            n = n + 1000
        end do outer
    end function
end module

program select_type_exit_01
    use select_type_exit_01_m
    implicit none
    type(holder_t) :: h, items(7)
    allocate(h%v, source=3)
    if (code(h, 5) /= 4) error stop 1
    if (code(h, 5) /= 2) error stop 2
    select type (v => h%v)
    type is (integer)
        if (v /= 13) error stop 3
    end select
    deallocate(h%v)
    allocate(h%v, source="abxc")
    if (code(h, 5) /= 10) error stop 4
    deallocate(h%v)
    allocate(h%v, source="abc")
    if (code(h, 5) /= -12) error stop 5
    deallocate(h%v)
    allocate(h%v, source=circle_t(2, 1.0))
    if (code(h, 5) /= 12) error stop 6
    if (code(h, 6) /= 212) error stop 7
    deallocate(h%v)
    allocate(h%v, source=.true.)
    if (code(h, 5) /= 10) error stop 8
    if (code(h, 0) /= 12) error stop 9

    allocate(items(1)%v, source=3)
    allocate(items(2)%v, source=-1)
    allocate(items(3)%v, source=0)
    allocate(items(4)%v, source=2.0)
    allocate(items(5)%v, source=1.0)
    allocate(items(6)%v, source=9)
    allocate(items(7)%v, source=1)
    if (nested(items) /= 24102) error stop 10
    print *, "ok"
end program
