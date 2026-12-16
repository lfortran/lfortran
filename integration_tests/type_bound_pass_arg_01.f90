module type_bound_pass_arg_01_mod
    implicit none

    type :: other_t
        integer :: val = 0
    end type

    type :: box_t
        integer :: total = 0
    contains
        procedure, pass(res) :: set_third
        procedure, pass(res) :: set_second
        procedure, pass(res) :: set_opt
        procedure, pass(res) :: compute_third
        generic :: gen_set => set_third
        generic :: gen_compute => compute_third
    end type

contains

    subroutine set_third(n, old, res)
        integer, intent(in) :: n
        type(other_t), intent(in) :: old
        class(box_t), intent(inout) :: res
        res%total = n + old%val
    end subroutine

    subroutine set_second(old, res, n)
        type(other_t), intent(in) :: old
        class(box_t), intent(inout) :: res
        integer, intent(in) :: n
        res%total = old%val * 10 + n
    end subroutine

    subroutine set_opt(n, opt, res)
        integer, intent(in) :: n
        integer, intent(in), optional :: opt
        class(box_t), intent(inout) :: res
        if (present(opt)) then
            res%total = n + opt
        else
            res%total = n
        end if
    end subroutine

    function compute_third(n, old, res) result(r)
        integer, intent(in) :: n
        type(other_t), intent(in) :: old
        class(box_t), intent(in) :: res
        integer :: r
        r = n + old%val + res%total
    end function

end module

program type_bound_pass_arg_01
    use type_bound_pass_arg_01_mod
    implicit none
    type(other_t) :: b
    type(box_t) :: c
    integer :: r

    b%val = 100

    ! PASS(res) on 3rd dummy: positional and keyword calls
    call c%set_third(7, b)
    if (c%total /= 107) error stop

    call c%set_third(old=b, n=13)
    if (c%total /= 113) error stop

    call c%set_third(15, old=b)
    if (c%total /= 115) error stop

    ! PASS(res) on 2nd dummy: positional and keyword calls
    call c%set_second(b, 9)
    if (c%total /= 1009) error stop

    call c%set_second(n=11, old=b)
    if (c%total /= 1011) error stop

    call c%set_second(b, n=12)
    if (c%total /= 1012) error stop

    ! PASS(res) on 3rd dummy with optional dummy before res
    call c%set_opt(5)
    if (c%total /= 5) error stop

    call c%set_opt(5, 20)
    if (c%total /= 25) error stop

    call c%set_opt(n=5, opt=30)
    if (c%total /= 35) error stop

    ! PASS(res) on 3rd dummy in a type-bound function
    r = c%compute_third(4, b)
    if (r /= 139) error stop

    r = c%compute_third(old=b, n=6)
    if (r /= 141) error stop

    ! Generic type-bound subroutine with PASS(res) on 3rd dummy
    call c%gen_set(8, b)
    if (c%total /= 108) error stop

    call c%gen_set(old=b, n=17)
    if (c%total /= 117) error stop

    ! Generic type-bound function with PASS(res) on 3rd dummy
    r = c%gen_compute(4, b)
    if (r /= 221) error stop

    r = c%gen_compute(old=b, n=6)
    if (r /= 223) error stop

    r = c%gen_compute(5, old=b)
    if (r /= 222) error stop

    print *, "ok"
end program
