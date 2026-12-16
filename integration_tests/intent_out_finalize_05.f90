module intent_out_finalize_05_m
    implicit none
    integer :: log_order = 0
    integer :: seen_base_v = -1
    integer :: seen_child_k = -1

    type :: leaf
        integer :: x = 10
    contains
        final :: leaf_fin
    end type

    type :: base
        integer :: v = 1
    contains
        final :: base_fin
    end type

    type, extends(base) :: mid
        type(leaf) :: item
    end type

    type, extends(mid) :: child
        integer :: k = 3
    contains
        final :: child_fin
    end type

    type, extends(base) :: ext_no_fin
        integer :: e = 2
    end type

    type :: holder
        type(ext_no_fin) :: inner
    end type

contains

    subroutine leaf_fin(self)
        type(leaf), intent(inout) :: self
        log_order = log_order * 10 + 2
    end subroutine

    subroutine base_fin(self)
        type(base), intent(inout) :: self
        log_order = log_order * 10 + 1
        seen_base_v = self%v
    end subroutine

    subroutine child_fin(self)
        type(child), intent(inout) :: self
        log_order = log_order * 10 + 3
        seen_child_k = self%k
    end subroutine

    subroutine reset_ext(x)
        type(ext_no_fin), intent(out) :: x
    end subroutine

    subroutine reset_child(x)
        type(child), intent(out) :: x
    end subroutine

    subroutine reset_holder(h)
        type(holder), intent(out) :: h
    end subroutine

    subroutine reset_holder_arr(h)
        type(holder), intent(out) :: h(:)
    end subroutine

    subroutine reset_opt(x)
        type(ext_no_fin), intent(out), optional :: x
    end subroutine

end module

program intent_out_finalize_05
    use intent_out_finalize_05_m
    implicit none
    call run_tests()
contains
    subroutine run_tests()
        type(ext_no_fin) :: e
        type(child) :: c
        type(holder) :: h
        type(holder) :: ha(2)

        ! 1. Extended type without its own finalizer: parent finalizer runs
        !    with the old value, then defaults are restored.
        e%v = 42
        e%e = 99
        log_order = 0
        seen_base_v = -1
        call reset_ext(e)
        if (log_order /= 1) error stop 1
        if (seen_base_v /= 42) error stop 2
        if (e%v /= 1 .or. e%e /= 2) error stop 3

        ! 2. Three-level hierarchy with finalizable component in middle level:
        !    child_fin (3) -> mid%item leaf_fin (2) -> base_fin (1).
        c%v = 11
        c%item%x = 22
        c%k = 33
        log_order = 0
        seen_base_v = -1
        seen_child_k = -1
        call reset_child(c)
        if (log_order /= 321) error stop 4
        if (seen_child_k /= 33 .or. seen_base_v /= 11) error stop 5
        if (c%v /= 1 .or. c%item%x /= 10 .or. c%k /= 3) error stop 6

        ! 3. Component whose type extends a finalizable parent without its own
        !    finalizer.
        h%inner%v = 77
        h%inner%e = 88
        log_order = 0
        seen_base_v = -1
        call reset_holder(h)
        if (log_order /= 1) error stop 7
        if (seen_base_v /= 77) error stop 8
        if (h%inner%v /= 1 .or. h%inner%e /= 2) error stop 9

        ! 4. Optional dummy: absent does nothing, present finalizes parent.
        log_order = 0
        call reset_opt()
        if (log_order /= 0) error stop 10
        e%v = 55
        seen_base_v = -1
        call reset_opt(e)
        if (log_order /= 1 .or. seen_base_v /= 55) error stop 11
        if (e%v /= 1 .or. e%e /= 2) error stop 12

        ! 5. Array dummy whose element type has a scalar component of an
        !    extended type with a finalizable parent.
        ha(1)%inner%v = 61
        ha(2)%inner%v = 62
        log_order = 0
        seen_base_v = -1
        call reset_holder_arr(ha)
        if (log_order /= 11) error stop 13
        if (seen_base_v /= 62) error stop 14
        if (ha(1)%inner%v /= 1 .or. ha(2)%inner%v /= 1) error stop 15

        print '(a)', 'intent_out_finalize_05 ok'
    end subroutine
end program
