! A structure constructor may give a private component a value within the
! module that defines its type, including its procedures, type-bound
! procedures and submodules. Outside it, a constructor may omit a private
! component that has default initialization and give values to the public
! components only (C7107, #16102). A whole parent given positionally is the
! parent component, even when the parent type has a single, private
! component. A generic interface named like the type overrides the
! constructor and is not checked.
module derived_types_private_component_02_m
    implicit none
    private
    public :: acc_t, rec_t, vec_t, base_t, one_t, zero_acc, make_acc, &
        acc_value, rec_sum, vec_sum, base_sum, make_one, one_value, reset

    type :: acc_t
        private
        integer :: n = 0
        integer, public :: label = 0
        integer :: hist(2) = 0
    contains
        procedure :: doubled
    end type

    type :: rec_t
        integer :: a
        integer, private :: b = 3
    end type

    type :: vec_t
        private
        integer :: x = 0
        integer :: y = 0
    end type

    interface vec_t
        module procedure new_vec
    end interface

    type :: base_t
        integer :: p = 1
        integer, private :: q = 2
    end type

    type :: one_t
        private
        integer :: s = 1
    end type

    type(acc_t), parameter :: zero_acc = acc_t(0, -1, [0, 0])

    interface
        module subroutine reset(c, n)
            type(acc_t), intent(inout) :: c
            integer, intent(in) :: n
        end subroutine
    end interface

contains

    function make_acc(n) result(c)
        integer, intent(in) :: n
        type(acc_t) :: c
        c = acc_t(n, hist=[n, 2*n])
    end function

    integer function acc_value(c)
        type(acc_t), intent(in) :: c
        acc_value = c%n + sum(c%hist) + c%label
    end function

    function doubled(self) result(c)
        class(acc_t), intent(in) :: self
        type(acc_t) :: c
        c = acc_t(n=2*self%n, label=self%label, hist=2*self%hist)
    end function

    integer function rec_sum(r)
        type(rec_t), intent(in) :: r
        rec_sum = r%a + r%b
    end function

    ! The keywords match no specific procedure of the generic, so this is
    ! the structure constructor.
    function new_vec(i, j) result(v)
        integer, intent(in) :: i, j
        type(vec_t) :: v
        v = vec_t(x=10*i, y=j)
    end function

    integer function vec_sum(v)
        type(vec_t), intent(in) :: v
        vec_sum = v%x + v%y
    end function

    integer function base_sum(b)
        class(base_t), intent(in) :: b
        base_sum = b%p + b%q
    end function

    function make_one(s) result(o)
        integer, intent(in) :: s
        type(one_t) :: o
        o = one_t(s)
    end function

    integer function one_value(o)
        class(one_t), intent(in) :: o
        one_value = o%s
    end function

end module

submodule (derived_types_private_component_02_m) derived_types_private_component_02_s
    implicit none
contains
    module subroutine reset(c, n)
        type(acc_t), intent(inout) :: c
        integer, intent(in) :: n
        c = acc_t(n, c%label, [0, n])
    end subroutine
end submodule

module derived_types_private_component_02_ext
    use derived_types_private_component_02_m, only: base_t, one_t, make_one
    implicit none
    type, extends(base_t) :: child_t
        integer :: r = 5
    end type
    type, extends(one_t) :: kid_t
        integer :: k = 0
    end type
contains
    function make_child(p, r) result(c)
        integer, intent(in) :: p, r
        type(child_t) :: c
        c = child_t(p)
        if (c%r /= 5) error stop
        c%r = r
    end function

    function make_kid(s, k) result(c)
        integer, intent(in) :: s, k
        type(kid_t) :: c
        c = kid_t(make_one(s), k)
    end function
end module

program derived_types_private_component_02
    use derived_types_private_component_02_m
    use derived_types_private_component_02_ext
    implicit none
    type(acc_t) :: c
    type(rec_t) :: r
    type(vec_t) :: v
    type(child_t) :: ch
    type(kid_t) :: kd

    c = acc_t()
    if (acc_value(c) /= 0) error stop
    c = acc_t(label=7)
    if (acc_value(c) /= 7) error stop
    if (acc_value(zero_acc) /= -1) error stop

    c = make_acc(4)
    if (acc_value(c) /= 16) error stop
    c%label = 1
    c = c%doubled()
    ! n = 8, hist = [8, 16], label = 1
    if (acc_value(c) /= 33) error stop
    call reset(c, 5)
    if (acc_value(c) /= 11) error stop

    r = rec_t(4)
    if (rec_sum(r) /= 7) error stop
    r = rec_t(a=6)
    if (rec_sum(r) /= 9) error stop

    v = vec_t(2, 9)
    if (vec_sum(v) /= 29) error stop

    ch = child_t(r=8)
    if (base_sum(ch) /= 3 .or. ch%r /= 8) error stop
    ch = child_t(base_t=base_t(p=10), r=1)
    if (base_sum(ch) /= 12 .or. ch%r /= 1) error stop
    ch = make_child(20, 2)
    if (base_sum(ch) /= 22 .or. ch%r /= 2) error stop

    kd = kid_t(one_t=make_one(7), k=2)
    if (one_value(kd) /= 7 .or. kd%k /= 2) error stop
    kd = kid_t(make_one(8), 3)
    if (one_value(kd%one_t) /= 8 .or. kd%k /= 3) error stop
    kd = make_kid(9, 4)
    if (one_value(kd) /= 9 .or. kd%k /= 4) error stop
    kd = kid_t(k=5)
    if (one_value(kd) /= 1 .or. kd%k /= 5) error stop
    print *, "ok"
end program
