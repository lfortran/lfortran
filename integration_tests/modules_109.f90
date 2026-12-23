module m109_a
    implicit none
    integer :: b_c_var = 10
    type :: b_c_t
        integer :: x = 100
    end type
contains
    integer function b_c()
        b_c = 1
    end function
    integer function get_t_val(obj)
        type(b_c_t), intent(in) :: obj
        get_t_val = obj%x
    end function
end module

module m109_a_b
    implicit none
    integer :: c_var = 20
    type :: c_t
        integer :: y = 200
    end type
contains
    integer function c()
        c = 2
    end function
    integer function get_ct_val(obj)
        type(c_t), intent(in) :: obj
        get_ct_val = obj%y
    end function
end module

program modules_109
    use m109_a
    use m109_a_b
    implicit none
    type(b_c_t) :: t1
    type(c_t) :: t2
    t1 = b_c_t(100)
    t2 = c_t(200)
    if (b_c() /= 1) error stop 1
    if (c() /= 2) error stop 2
    if (b_c_var /= 10) error stop 3
    if (c_var /= 20) error stop 4
    if (get_t_val(t1) /= 100) error stop 5
    if (get_ct_val(t2) /= 200) error stop 6
    print *, b_c(), c(), b_c_var, c_var
end program
