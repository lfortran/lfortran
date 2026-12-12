! A generic interface named like a use-associated derived type (#16100)
module derived_types_generic_host_local_01_t_mod
    implicit none
    type :: tt
        real :: x = 0
    end type
end module

module derived_types_generic_host_local_01_a_mod
    use derived_types_generic_host_local_01_t_mod, only: tt
    implicit none
    interface tt
        module procedure from_int
    end interface
contains
    function from_int(i) result(r)
        integer, intent(in) :: i
        type(tt) :: r
        r%x = 10*i
    end function

    function twice(i) result(r)
        integer, intent(in) :: i
        type(tt) :: r
        r = tt(2*i)
    end function
end module

module derived_types_generic_host_local_01_b_mod
    use derived_types_generic_host_local_01_t_mod, only: tt
    implicit none
    interface tt
        module procedure from_char
    end interface
contains
    function from_char(c) result(r)
        character(*), intent(in) :: c
        type(tt) :: r
        r%x = len(c)
    end function
end module

module derived_types_generic_host_local_01_c_mod
    implicit none
contains
    subroutine check_renamed()
        use derived_types_generic_host_local_01_a_mod, uu => tt
        use derived_types_generic_host_local_01_b_mod, uu => tt
        type(uu) :: u, v, w
        u = uu(7)
        if (abs(u%x - 70.0) > 1e-6) error stop
        v = uu("abcdef")
        if (abs(v%x - 6.0) > 1e-6) error stop
        w = uu(1.5)
        if (abs(w%x - 1.5) > 1e-6) error stop
        print *, u%x, v%x, w%x
    end subroutine
end module

module derived_types_generic_host_local_01_d_mod
    use derived_types_generic_host_local_01_a_mod, only: tt
    implicit none
contains
    subroutine check_host()
        use derived_types_generic_host_local_01_b_mod, only: tt
        type(tt) :: u, v, w, z
        u = tt("abcdef")
        if (abs(u%x - 6.0) > 1e-6) error stop
        v = tt(1.5)
        if (abs(v%x - 1.5) > 1e-6) error stop
        ! Matches only a specific of the host's generic `tt`
        w = tt(4)
        if (abs(w%x - 40.0) > 1e-6) error stop
        z = tt(i=5)
        if (abs(z%x - 50.0) > 1e-6) error stop
        print *, u%x, v%x, w%x, z%x
    end subroutine
end module

program derived_types_generic_host_local_01
    use derived_types_generic_host_local_01_a_mod, only: tt, twice
    use derived_types_generic_host_local_01_b_mod, only: tt
    use derived_types_generic_host_local_01_c_mod, only: check_renamed
    use derived_types_generic_host_local_01_d_mod, only: check_host
    implicit none
    type(tt) :: u, v, w, z
    u = tt(3)
    if (abs(u%x - 30.0) > 1e-6) error stop
    v = tt("abcd")
    if (abs(v%x - 4.0) > 1e-6) error stop
    w = tt(2.5)
    if (abs(w%x - 2.5) > 1e-6) error stop
    z = twice(5)
    if (abs(z%x - 100.0) > 1e-6) error stop
    print *, u%x, v%x, w%x, z%x
    call check_renamed()
    call check_host()
end program
