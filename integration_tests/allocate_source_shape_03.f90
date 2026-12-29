! Array function results with a run-time extent that GFortran 16 does not
! handle: a polymorphic result in SOURCE= (the program crashes), character
! results of run-time length in SOURCE= and a finalizable allocatable result
! in MOLD= (it does not compile them). The function is referenced once.
module allocate_source_shape_03_mod
    implicit none
    type :: t
        integer, allocatable :: v(:)
    end type
    type, extends(t) :: u
        integer :: extra = 0
    end type
    type :: f
        integer, allocatable :: v(:)
    contains
        final :: finalize_array
    end type
    integer :: calls = 0, finalized = 0
contains
    subroutine finalize_array(x)
        type(f), intent(inout) :: x(:)
        finalized = finalized + size(x)
    end subroutine

    function class_result(n) result(r)
        integer, intent(in) :: n
        class(t), allocatable :: r(:)
        calls = calls + 1
        allocate(u :: r(0:n-1))
        select type (r)
        type is (u)
            r%extra = n
        end select
    end function

    function final_result(n) result(r)
        integer, intent(in) :: n
        type(f), allocatable :: r(:)
        integer :: i
        calls = calls + 1
        allocate(r(n))
        do i = 1, n
            allocate(r(i)%v(i))
        end do
    end function

    function chars(l, k) result(r)
        integer, intent(in) :: l, k
        character(len=l) :: r(k)
        calls = calls + 1
        r = repeat("z", l)
    end function

    function chars_fixed_shape(l) result(r)
        integer, intent(in) :: l
        character(len=l) :: r(3)
        calls = calls + 1
        r = repeat("y", l)
    end function

    function chars_allocatable(l) result(r)
        integer, intent(in) :: l
        character(len=l), allocatable :: r(:)
        calls = calls + 1
        allocate(r(0:1))
        r = repeat("x", l)
    end function

    subroutine check_class()
        class(t), allocatable :: a(:)
        integer :: n
        n = 3
        calls = 0
        allocate(a, source=class_result(n))
        if (size(a) /= 3 .or. calls /= 1) error stop 1
        if (lbound(a, 1) /= 1) error stop 17
        select type (a)
        type is (u)
            if (any(a%extra /= 3)) error stop 2
        class default
            error stop 3
        end select
    end subroutine

    subroutine check_mold()
        type(f), allocatable :: a(:)
        integer :: n
        n = 3
        calls = 0
        finalized = 0
        allocate(a, mold=final_result(n))
        if (size(a) /= 3 .or. calls /= 1) error stop 4
        if (allocated(a(1)%v) .or. allocated(a(3)%v)) error stop 5
        if (finalized /= 3) error stop 6
    end subroutine

    subroutine check_characters()
        character(len=:), allocatable :: c(:)
        class(*), allocatable :: y(:)
        integer :: n
        n = 4
        calls = 0
        allocate(c, source=chars(n, 2))
        if (len(c) /= 4 .or. size(c) /= 2 .or. calls /= 1) error stop 7
        if (any(c /= "zzzz")) error stop 8
        deallocate(c)
        allocate(c, source=chars_fixed_shape(n))
        if (len(c) /= 4 .or. size(c) /= 3 .or. calls /= 2) error stop 9
        if (any(c /= "yyyy")) error stop 10
        deallocate(c)
        allocate(c, source=chars_allocatable(n))
        if (len(c) /= 4 .or. size(c) /= 2 .or. calls /= 3) error stop 11
        if (any(c /= "xxxx")) error stop 12
        if (lbound(c, 1) /= 1) error stop 18
        n = 3
        allocate(y, source=chars(n, 2))
        if (calls /= 4) error stop 13
        select type (y)
        type is (character(*))
            if (len(y) /= 3 .or. size(y) /= 2) error stop 14
            if (any(y /= "zzz")) error stop 15
        class default
            error stop 16
        end select
    end subroutine
end module

program allocate_source_shape_03
    use allocate_source_shape_03_mod
    implicit none
    call check_class()
    call check_mold()
    call check_characters()
    print *, "ok"
end program
