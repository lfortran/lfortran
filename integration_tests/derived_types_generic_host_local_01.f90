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
        r%x = i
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

program derived_types_generic_host_local_01
    use derived_types_generic_host_local_01_a_mod, only: tt, twice
    use derived_types_generic_host_local_01_b_mod, only: tt
    implicit none
    type(tt) :: u, v, w, z
    u = tt(3)
    if (abs(u%x - 3.0) > 1e-6) error stop
    v = tt("abcd")
    if (abs(v%x - 4.0) > 1e-6) error stop
    w = tt(2.5)
    if (abs(w%x - 2.5) > 1e-6) error stop
    z = twice(5)
    if (abs(z%x - 10.0) > 1e-6) error stop
    print *, u%x, v%x, w%x, z%x
end program
