module pass_array_by_data_25_base_mod
    implicit none
    type :: base_t
        integer :: x = 1
    end type base_t
end module pass_array_by_data_25_base_mod

module pass_array_by_data_25_work_mod
    implicit none
contains
    subroutine extend_imported(arr)
        use pass_array_by_data_25_base_mod, only: base_t
        integer, intent(in) :: arr(:)
        type, extends(base_t) :: child_t
            integer :: y = 2
        end type child_t
        type(child_t) :: c
        c%x = arr(1)
        c%y = arr(2)
        if (c%x /= 10 .or. c%y /= 20) error stop 1
    end subroutine extend_imported

    subroutine extend_local(arr)
        integer, intent(in) :: arr(:)
        type :: local_base_t
            integer :: a = 3
        end type local_base_t
        type, extends(local_base_t) :: local_child_t
            integer :: b = 4
        end type local_child_t
        type(local_child_t) :: c
        c%a = arr(1) + 1
        c%b = arr(2) + 2
        if (c%a /= 11 .or. c%b /= 22) error stop 2
    end subroutine extend_local
end module pass_array_by_data_25_work_mod

program pass_array_by_data_25
    use pass_array_by_data_25_work_mod, only: extend_imported, extend_local
    implicit none
    integer :: a(2)
    a = [10, 20]
    call extend_imported(a)
    call extend_local(a)
    print *, "ok"
end program pass_array_by_data_25
