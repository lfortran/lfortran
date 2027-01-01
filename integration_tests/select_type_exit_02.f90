program select_type_exit_02
    implicit none

    type :: base_t
        integer :: x = 0
    end type base_t

    type, extends(base_t) :: child_t
        integer :: y = 0
    end type child_t

    type :: other_t
        integer :: z = 0
    end type other_t

    class(*), allocatable :: t
    class(base_t), allocatable :: obj
    integer :: i, count, res
    integer :: arr(3)

    ! 1. Exit from type is (integer) on unlimited polymorphic selector
    res = 0
    t = 1
    which: select type (t)
    type is (integer)
        if (t == 1) then
            res = 10
            exit which
        end if
        error stop 1
    class default
        error stop 2
    end select which
    if (res /= 10) error stop 3

    ! 2. Exit from nested do loop inside named select type
    res = 0
    t = 2.5
    real_sel: select type (t)
    type is (real)
        do i = 1, 5
            res = res + 1
            if (i == 3) exit real_sel
        end do
        error stop 4
    class default
        error stop 5
    end select real_sel
    if (res /= 3) error stop 6

    ! 3. Exit from type is (derived) and class is (base) with associate name
    res = 0
    allocate(child_t :: obj)
    obj%x = 42
    derived_sel: select type (s => obj)
    type is (child_t)
        res = s%x
        exit derived_sel
        error stop 7
    class is (base_t)
        error stop 8
    end select derived_sel
    if (res /= 42) error stop 9

    res = 0
    class_sel: select type (s => obj)
    class is (base_t)
        res = s%x + 1
        exit class_sel
        error stop 10
    end select class_sel
    if (res /= 43) error stop 11

    ! 4. Exit from class default (with case-insensitive construct name)
    res = 0
    t = other_t(7)
    DEF_SEL: select type (t)
    type is (integer)
        error stop 12
    class default
        res = 77
        exit def_sel
        error stop 13
    end select DEF_SEL
    if (res /= 77) error stop 14

    ! 5. Nested named select type: exit outer from inner
    res = 0
    t = 5
    outer_sel: select type (t)
    type is (integer)
        inner_sel: select type (s => obj)
        class is (base_t)
            res = t + s%x
            exit outer_sel
            error stop 15
        end select inner_sel
        error stop 16
    end select outer_sel
    if (res /= 47) error stop 17

    ! 6. Named select type inside a do loop: exiting select type continues loop
    count = 0
    do i = 1, 4
        t = i
        loop_sel: select type (t)
        type is (integer)
            count = count + t
            if (t >= 2) exit loop_sel
            count = count + 100
        end select loop_sel
    end do
    ! i=1: +1+100 = 101; i=2: +2 = 103; i=3: +3 = 106; i=4: +4 = 110
    if (count /= 110) error stop 18

    ! 7. Named select rank with exit from nested do loop
    arr = [10, 20, 30]
    call check_select_rank(arr, res)
    if (res /= 30) error stop 19

    print *, "ok"

contains

    subroutine check_select_rank(a, out_val)
        integer, intent(in) :: a(..)
        integer, intent(out) :: out_val
        integer :: k
        out_val = 0
        rsel: select rank (a)
        rank (1)
            do k = 1, size(a)
                out_val = out_val + a(k)
                if (k == 2) exit rsel
            end do
            error stop 20
        rank default
            error stop 21
        end select rsel
    end subroutine check_select_rank

end program select_type_exit_02
