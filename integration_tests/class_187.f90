module class_187_mod
    implicit none

    type, abstract :: vector_func
        integer :: dim = 0
    contains
        procedure(eval_i), deferred :: eval
    end type

    abstract interface
        function eval_i(this) result(res)
            import :: vector_func
            class(vector_func), intent(in) :: this
            integer :: res
        end function
    end interface

    type :: toolhead
        integer :: id = 99
    contains
        procedure :: alloc_laser_func
    end type

    type, extends(toolhead) :: sub_toolhead
        integer :: extra = 7
    end type

    type :: seq_t
        sequence
        integer :: val = 0
    end type

    type :: laser_func
        integer :: dim = 0
        type(toolhead), pointer :: th => null()
    end type

    type, extends(vector_func) :: laser_vector_func
        type(toolhead), pointer :: th => null()
    contains
        procedure :: eval => laser_func_eval
    end type

    type :: poly_holder
        class(toolhead), pointer :: th => null()
    end type

    type :: upoly_holder
        class(*), pointer :: ptr => null()
    end type

    type :: seq_holder
        type(seq_t), pointer :: s => null()
    end type

contains

    subroutine make_fn(this, f)
        class(toolhead), intent(in), target :: this
        type(laser_func), allocatable, intent(out) :: f
        f = laser_func(dim=3, th=this)
    end subroutine

    subroutine alloc_laser_func(this, f)
        class(toolhead), intent(in), target :: this
        class(vector_func), allocatable, intent(out) :: f
        allocate(f, source=laser_vector_func(dim=3, th=this))
    end subroutine

    function laser_func_eval(this) result(res)
        class(laser_vector_func), intent(in) :: this
        integer :: res
        res = this%dim * 100 + this%th%id
    end function

    subroutine make_poly_holder(this, h)
        class(toolhead), intent(in), target :: this
        type(poly_holder), intent(out) :: h
        h = poly_holder(th=this)
    end subroutine

    subroutine make_poly_holder_sub(this, h)
        class(sub_toolhead), intent(in), target :: this
        type(poly_holder), intent(out) :: h
        h = poly_holder(th=this)
    end subroutine

    subroutine make_seq_holder(u, h)
        class(*), intent(in), target :: u
        type(seq_holder), intent(out) :: h
        h = seq_holder(s=u)
    end subroutine

end module

program class_187
    use class_187_mod
    implicit none

    type(toolhead), target :: t
    type(sub_toolhead), target :: s
    type(seq_t), target :: sq
    integer, target :: iv
    type(laser_func), allocatable :: lf
    class(vector_func), allocatable :: vf
    type(poly_holder) :: h1, h2, h3
    type(upoly_holder) :: uh
    type(seq_holder) :: sh

    ! 1. Concrete type(toolhead), pointer component initialized from class(toolhead)
    t%id = 42
    call make_fn(t, lf)
    if (lf%dim /= 3) error stop 1
    if (.not. associated(lf%th, t)) error stop 2
    if (lf%th%id /= 42) error stop 3
    ! Verify pointer association (not a copy)
    t%id = 55
    if (lf%th%id /= 55) error stop 4

    ! 2. Polymorphic allocatable source= with structure constructor
    call t%alloc_laser_func(vf)
    if (vf%eval() /= 355) error stop 5
    t%id = 77
    if (vf%eval() /= 377) error stop 6

    ! 3. Extended dynamic type passed as class(toolhead), target
    s%id = 12
    s%extra = 88
    call make_fn(s, lf)
    if (lf%th%id /= 12) error stop 7
    s%id = 34
    if (lf%th%id /= 34) error stop 8

    call s%alloc_laser_func(vf)
    if (vf%eval() /= 334) error stop 9
    s%id = 61
    if (vf%eval() /= 361) error stop 10

    ! 4. Polymorphic class(toolhead), pointer component from class(toolhead),
    !    class(sub_toolhead), type(toolhead), and type(sub_toolhead)
    call make_poly_holder(t, h1)
    if (h1%th%id /= 77) error stop 11
    t%id = 81
    if (h1%th%id /= 81) error stop 12

    call make_poly_holder_sub(s, h2)
    if (h2%th%id /= 61) error stop 13
    s%id = 92
    if (h2%th%id /= 92) error stop 14
    select type (p => h2%th)
    type is (sub_toolhead)
        if (p%extra /= 88) error stop 15
    class default
        error stop 16
    end select

    h3 = poly_holder(th=t)
    if (h3%th%id /= 81) error stop 17
    t%id = 83
    if (h3%th%id /= 83) error stop 18

    h3 = poly_holder(th=s)
    select type (p => h3%th)
    type is (sub_toolhead)
        if (p%id /= 92 .or. p%extra /= 88) error stop 19
    class default
        error stop 20
    end select

    ! 5. Unlimited polymorphic class(*), pointer component
    iv = 123
    uh = upoly_holder(ptr=iv)
    select type (p => uh%ptr)
    type is (integer)
        if (p /= 123) error stop 21
    class default
        error stop 22
    end select

    uh = upoly_holder(ptr=s)
    select type (p => uh%ptr)
    type is (sub_toolhead)
        if (p%id /= 92 .or. p%extra /= 88) error stop 23
    class default
        error stop 24
    end select

    ! 6. SEQUENCE type pointer component initialized from class(*)
    sq%val = 456
    call make_seq_holder(sq, sh)
    if (sh%s%val /= 456) error stop 25
    sq%val = 789
    if (sh%s%val /= 789) error stop 26

    print *, "ok"
end program
