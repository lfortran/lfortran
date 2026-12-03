! A nonpolymorphic TARGET array may be the actual of a class(t), pointer,
! intent(in) array dummy (F2018 15.5.2.7); the dummy becomes associated with it.
module pointer_intent_in_07_mod
    implicit none
    type :: t
        integer :: v = 0
    contains
        procedure :: get
    end type
    type :: holder
        type(t) :: arr(3)
        type(t), allocatable :: al(:)
    end type
contains
    integer function get(self)
        class(t), intent(in) :: self
        get = self%v
    end function

    subroutine check(p, lo, n, last)
        class(t), pointer, intent(in) :: p(:)
        integer, intent(in) :: lo, n, last
        if (.not. associated(p)) error stop 1
        if (lbound(p, 1) /= lo .or. size(p) /= n) error stop 2
        if (p(lo + n - 1)%v /= last) error stop 3
    end subroutine

    integer function total(p)
        class(t), pointer, intent(in) :: p(:)
        integer :: i
        total = 0
        do i = lbound(p, 1), ubound(p, 1)
            total = total + p(i)%get()
        end do
    end function

    integer function corner(p)
        class(t), pointer, intent(in) :: p(:,:)
        corner = p(ubound(p, 1), ubound(p, 2))%v
    end function

    integer function count_present(p)
        class(t), pointer, intent(in), optional :: p(:)
        count_present = 0
        if (present(p)) count_present = size(p)
    end function

    subroutine bump(p)
        class(t), pointer, intent(in) :: p(:)
        p%v = p%v + 100
    end subroutine

    subroutine pass_on(x, n, last)
        type(t), target, intent(in) :: x(:)
        integer, intent(in) :: n, last
        call check(x, 1, n, last)
    end subroutine
end module

program pointer_intent_in_07
    use pointer_intent_in_07_mod
    implicit none
    type(t), target :: a(3), m(2, 3)
    type(t), allocatable, target :: b(:), bm(:,:)
    type(holder), target :: h
    integer :: i, j

    a%v = [1, 2, 3]
    allocate(b(0:2))
    b%v = [4, 5, 6]
    do j = 1, 3
        do i = 1, 2
            m(i, j)%v = 10*i + j
        end do
    end do
    allocate(bm, source=m)
    h%arr%v = [11, 12, 13]
    allocate(h%al(2))
    h%al%v = [14, 15]

    call check(a, 1, 3, 3)
    call check(b, 0, 3, 6)
    call check(a(2:3), 1, 2, 3)
    call check(h%arr, 1, 3, 13)
    call check(h%al, 1, 2, 15)
    call pass_on(a, 3, 3)
    if (total(a) /= 6) error stop 10
    if (total(b) /= 15) error stop 11
    if (corner(m) /= 23) error stop 13
    if (corner(bm) /= 23) error stop 14
    if (count_present(a) /= 3) error stop 15
    if (count_present(b) /= 3) error stop 16
    if (count_present() /= 0) error stop 17
    call bump(a)
    call bump(b)
    if (any(a%v /= [101, 102, 103]) .or. any(b%v /= [104, 105, 106])) error stop 18
    print *, total(a), total(b), corner(m)
end program
