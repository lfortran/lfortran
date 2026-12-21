! A POINTER, INTENT(IN) dummy restricts only its pointer association status,
! not its target (Fortran 2018 8.5.10). Direct value assignment to the target
! (scalar, array, derived-type, polymorphic, defined assignment), passing the
! pointer to non-pointer INTENT(OUT)/INTENT(INOUT) dummies, and modifying the
! target of a POINTER component of a non-pointer INTENT(IN) derived-type dummy
! are all valid.
module pointer_intent_in_07_mod
    implicit none

    type :: item_t
        integer :: x = 0
        integer :: y = 0
        integer, pointer :: sub_ptr => null()
    contains
        procedure :: set_y => item_set_y
    end type

    type :: base_t
        integer :: x = 0
    contains
        procedure :: inc => base_inc
    end type

    type, extends(base_t) :: ext_t
        integer :: extra = 0
    end type

    type :: holder_t
        integer, pointer :: ip => null()
        integer, pointer :: ap(:) => null()
        type(item_t), pointer :: tp => null()
        class(base_t), pointer :: bp => null()
    end type

    type :: custom_t
        integer :: val = 0
    end type

    interface assignment(=)
        module procedure assign_custom_from_int
    end interface

contains

    subroutine item_set_y(self, v)
        class(item_t), intent(inout) :: self
        integer, intent(in) :: v
        self%y = v
    end subroutine

    subroutine base_inc(self)
        class(base_t), intent(inout) :: self
        self%x = self%x + 1
    end subroutine

    subroutine assign_custom_from_int(lhs, rhs)
        type(custom_t), intent(out) :: lhs
        integer, intent(in) :: rhs
        lhs%val = rhs * 2
    end subroutine

    subroutine set_scalar_out(x, v)
        integer, intent(out) :: x
        integer, intent(in) :: v
        x = v
    end subroutine

    subroutine bump_scalar_inout(x)
        integer, intent(inout) :: x
        x = x + 1
    end subroutine

    subroutine set_arr_out(a, v)
        integer, intent(out) :: a(:)
        integer, intent(in) :: v
        a = v
    end subroutine

    subroutine scale_arr_inout(a, f)
        integer, intent(inout) :: a(:)
        integer, intent(in) :: f
        a = a * f
    end subroutine

    subroutine modify_item(it)
        type(item_t), intent(inout) :: it
        it%x = it%x + 10
    end subroutine

    subroutine modify_base(obj)
        class(base_t), intent(inout) :: obj
        obj%x = obj%x + 5
    end subroutine

    ! 1. Scalar pointer, intent(in): direct assignment & passing to out/inout
    subroutine set_int_ptr(p, v)
        integer, pointer, intent(in) :: p
        integer, intent(in) :: v
        p = v
        call bump_scalar_inout(p)
        if (p /= v + 1) error stop "set_int_ptr bump failed"
        call set_scalar_out(p, v + 10)
    end subroutine

    subroutine set_real_complex_char_ptrs(rp, zp, cp, dp)
        real, pointer, intent(in) :: rp
        complex, pointer, intent(in) :: zp
        character(len=*), pointer, intent(in) :: cp
        character(len=:), pointer, intent(in) :: dp
        rp = 3.5
        zp = (1.0, 2.0)
        zp%re = 4.0
        zp%im = 5.0
        cp = "abc"
        dp = "hello"
    end subroutine

    ! 2. Array pointer, intent(in): whole, broadcast, section, element, calls
    subroutine set_array_ptrs(pa, ra)
        integer, pointer, intent(in) :: pa(:)
        real, pointer, intent(in) :: ra(:,:)
        pa = 5
        if (any(pa /= 5)) error stop "pa broadcast failed"
        pa = [10, 20, 30]
        pa(:) = pa(:) + 1
        pa(2) = 99
        call bump_scalar_inout(pa(2))
        call scale_arr_inout(pa, 2)
        if (any(pa /= [22, 200, 62])) error stop "pa ops failed"
        call set_arr_out(pa, 7)
        pa(3) = 77

        ra = 2.5
        ra(1, 2) = 7.5
    end subroutine

    ! 3. Derived-type pointer, intent(in): whole, component, TBP, nested pointer
    subroutine set_item_ptr(tp, extra_tgt)
        type(item_t), pointer, intent(in) :: tp
        integer, target, intent(inout) :: extra_tgt
        tp = item_t(11, 22, null())
        tp%x = 33
        call tp%set_y(44)
        call modify_item(tp)
        ! tp itself is a pointer, so tp%sub_ptr is part of tp's target:
        ! allocating, associating, modifying, deallocating, nullifying it is valid.
        allocate(tp%sub_ptr)
        tp%sub_ptr = 55
        if (tp%sub_ptr /= 55) error stop "tp%sub_ptr alloc value failed"
        deallocate(tp%sub_ptr)
        tp%sub_ptr => extra_tgt
        tp%sub_ptr = 66
        nullify(tp%sub_ptr)
    end subroutine

    ! 4. Polymorphic pointer, intent(in): component, TBP, select type, call
    subroutine set_poly_ptr(bp)
        class(base_t), pointer, intent(in) :: bp
        bp%x = 70
        call bp%inc()
        call modify_base(bp)
        select type (bp)
        type is (ext_t)
            bp%extra = 88
        end select
    end subroutine

    ! 5. Non-pointer intent(in) derived type with pointer components
    subroutine modify_holder(h)
        type(holder_t), intent(in) :: h
        h%ip = 123
        call bump_scalar_inout(h%ip)

        h%ap = [4, 5, 6]
        h%ap(2) = 50
        h%ap(:) = h%ap(:) + 1
        call scale_arr_inout(h%ap, 2)

        h%tp = item_t(200, 201, null())
        h%tp%x = 202
        call h%tp%set_y(203)
        ! Traversing pointer component h%tp reaches its target, so sub_ptr may
        ! be allocated and deallocated.
        allocate(h%tp%sub_ptr)
        h%tp%sub_ptr = 999
        if (h%tp%sub_ptr /= 999) error stop "h%tp%sub_ptr failed"
        deallocate(h%tp%sub_ptr)

        h%bp%x = 300
        call h%bp%inc()
        call modify_base(h%bp)
    end subroutine

    ! 6. Defined assignment to pointer, intent(in) dummy
    subroutine set_custom_ptr(p, v)
        type(custom_t), pointer, intent(in) :: p
        integer, intent(in) :: v
        p = v
    end subroutine

end module pointer_intent_in_07_mod

program pointer_intent_in_07
    use pointer_intent_in_07_mod
    implicit none

    integer, target :: i, extra_tgt
    real, target :: r, r2d(2, 2)
    complex, target :: z
    character(len=3), target :: cfix
    character(len=:), allocatable, target :: cdef
    integer, target :: arr(3)
    type(item_t), target :: it
    type(ext_t), target :: ex
    type(custom_t), target :: cust
    type(holder_t) :: h

    integer, pointer :: pi, pa(:)
    real, pointer :: pr, pr2d(:,:)
    complex, pointer :: pz
    character(len=3), pointer :: pcfix
    character(len=:), pointer :: pcdef
    type(item_t), pointer :: pitem
    class(base_t), pointer :: ppoly
    type(custom_t), pointer :: pcust

    ! 1. Scalar pointer & non-pointer target actual
    i = 0
    pi => i
    call set_int_ptr(pi, 5)
    if (i /= 15) error stop "scalar pointer target wrong"
    call set_int_ptr(i, 20)
    if (i /= 30) error stop "non-pointer target actual wrong"

    r = 0.0
    z = (0.0, 0.0)
    cfix = "   "
    cdef = "world"
    pr => r
    pz => z
    pcfix => cfix
    pcdef => cdef
    call set_real_complex_char_ptrs(pr, pz, pcfix, pcdef)
    if (abs(r - 3.5) > 1.0e-6) error stop "real target wrong"
    if (abs(real(z) - 4.0) > 1.0e-6 .or. abs(aimag(z) - 5.0) > 1.0e-6) error stop "complex target wrong"
    if (cfix /= "abc") error stop "fixed char target wrong"
    if (cdef /= "hello") error stop "deferred char target wrong"

    ! 2. Array pointers
    arr = 0
    r2d = 0.0
    pa => arr
    pr2d => r2d
    call set_array_ptrs(pa, pr2d)
    if (any(arr /= [7, 7, 77])) error stop "int array target wrong"
    if (abs(r2d(1, 1) - 2.5) > 1.0e-6 .or. abs(r2d(1, 2) - 7.5) > 1.0e-6) error stop "real 2d array target wrong"

    ! 3. Derived-type pointer
    extra_tgt = 0
    pitem => it
    call set_item_ptr(pitem, extra_tgt)
    if (it%x /= 43 .or. it%y /= 44) error stop "item target wrong"
    if (extra_tgt /= 66) error stop "extra_tgt wrong"
    if (associated(it%sub_ptr)) error stop "sub_ptr should be nullified"

    ! 4. Polymorphic pointer
    ppoly => ex
    call set_poly_ptr(ppoly)
    if (ex%x /= 76 .or. ex%extra /= 88) error stop "poly target wrong"

    ! 5. Non-pointer intent(in) derived type with pointer components
    i = 0
    arr = 0
    h%ip => i
    h%ap => arr
    h%tp => it
    h%bp => ex
    call modify_holder(h)
    if (i /= 124) error stop "holder ip wrong"
    if (any(arr /= [10, 102, 14])) error stop "holder ap wrong"
    if (it%x /= 202 .or. it%y /= 203) error stop "holder tp wrong"
    if (ex%x /= 306) error stop "holder bp wrong"

    ! 6. Defined assignment
    pcust => cust
    call set_custom_ptr(pcust, 21)
    if (cust%val /= 42) error stop "defined assignment to pointer intent(in) wrong"

    print *, "ok"
end program pointer_intent_in_07
