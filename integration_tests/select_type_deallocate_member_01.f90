program select_type_deallocate_member_01
    implicit none

    type :: base_t
        integer, allocatable :: base_arr(:)
    end type base_t

    type, extends(base_t) :: node_t
        integer, pointer :: p => null()
        class(*), pointer :: val => null()
    end type node_t

    call test_upoly_type_is()
    call test_upoly_class_is()
    call test_poly_type_is()

    print *, "ok"
contains

    subroutine test_upoly_type_is()
        class(*), pointer :: raw
        type(node_t), target :: n
        integer, pointer :: x, y

        allocate(n%base_arr(3))
        n%base_arr = [10, 20, 30]
        allocate(x)
        x = 42
        allocate(y)
        y = 99
        n%p => x
        n%val => y
        raw => n

        select type (raw)
        type is (node_t)
            if (.not. associated(raw%val)) error stop 1
            deallocate(raw%val)
            if (associated(raw%val)) error stop 2

            if (.not. associated(raw%p)) error stop 3
            deallocate(raw%p)
            if (associated(raw%p)) error stop 4

            if (.not. allocated(raw%base_arr)) error stop 5
            deallocate(raw%base_arr)
            if (allocated(raw%base_arr)) error stop 6
        class default
            error stop 7
        end select

        if (associated(n%val)) error stop 8
        if (associated(n%p)) error stop 9
        if (allocated(n%base_arr)) error stop 10
    end subroutine test_upoly_type_is

    subroutine test_upoly_class_is()
        class(*), pointer :: raw
        type(node_t), target :: n
        integer, pointer :: x

        allocate(x)
        x = 7
        n%val => x
        raw => n

        select type (raw)
        class is (node_t)
            if (.not. associated(raw%val)) error stop 11
            deallocate(raw%val)
            if (associated(raw%val)) error stop 12
        class default
            error stop 13
        end select

        if (associated(n%val)) error stop 14
    end subroutine test_upoly_class_is

    subroutine test_poly_type_is()
        class(base_t), pointer :: bp
        type(node_t), target :: n
        integer, pointer :: x

        allocate(n%base_arr(2))
        n%base_arr = [1, 2]
        allocate(x)
        x = 55
        n%val => x
        bp => n

        select type (bp)
        type is (node_t)
            if (.not. allocated(bp%base_arr)) error stop 15
            deallocate(bp%base_arr)
            if (allocated(bp%base_arr)) error stop 16

            if (.not. associated(bp%val)) error stop 17
            deallocate(bp%val)
            if (associated(bp%val)) error stop 18
        class default
            error stop 19
        end select

        if (allocated(n%base_arr)) error stop 20
        if (associated(n%val)) error stop 21
    end subroutine test_poly_type_is

end program select_type_deallocate_member_01
