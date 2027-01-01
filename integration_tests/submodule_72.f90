module sm72_a
    implicit none
    interface
        module integer function get_impl()
        end function
        module integer function get_bc()
        end function
    end interface
end module

module sm72_a_b
    implicit none
    interface
        module integer function get_c()
        end function
    end interface
end module

module sm72_a__submod_impl
    implicit none
    integer :: k = 2
end module

submodule (sm72_a) impl
    implicit none
    integer :: k = 1
    type :: local_t
        integer :: v = 7
    end type
contains
    module integer function get_impl()
        class(local_t), allocatable :: obj
        allocate(local_t :: obj)
        get_impl = k + obj%v
    end function
end submodule

submodule (sm72_a) b_c
    implicit none
    integer :: d = 30
contains
    module integer function get_bc()
        get_bc = d
    end function
end submodule

submodule (sm72_a_b) c
    implicit none
    integer :: d = 40
contains
    module integer function get_c()
        get_c = d
    end function
end submodule

program submodule_72
    use sm72_a
    use sm72_a_b
    use sm72_a__submod_impl
    implicit none
    if (get_impl() /= 8) error stop 1
    if (k /= 2) error stop 2
    if (get_bc() /= 30) error stop 3
    if (get_c() /= 40) error stop 4
    print *, get_impl(), k, get_bc(), get_c()
end program
