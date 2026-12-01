program arrays_reshape_65
    ! reshape of an explicit-shape dummy of a derived type with an
    ! allocatable component: every element of the result owns a copy (#13796)
    implicit none
    type :: t
        integer, allocatable :: a(:)
    end type t
    type(t) :: src(4), dst(2,2)
    integer :: i
    do i = 1, 4
        allocate(src(i)%a(2))
        src(i)%a = [i, 10*i]
    end do
    call sub(src, dst)
    do i = 1, 4
        src(i)%a = -1
    end do
    if (any(dst(1,1)%a /= [1, 10])) error stop
    if (any(dst(2,1)%a /= [2, 20])) error stop
    if (any(dst(1,2)%a /= [3, 30])) error stop
    if (any(dst(2,2)%a /= [4, 40])) error stop
    call sub_runtime(src, 4, dst)
    if (any(dst(2,2)%a /= [-1, -1])) error stop
    src(4)%a = 5
    if (any(dst(2,2)%a /= [-1, -1])) error stop
    print *, "ok"
contains
    subroutine sub(s, d)
        type(t), intent(in) :: s(4)
        type(t), intent(out) :: d(2,2)
        d = reshape(s, [2, 2])
    end subroutine sub

    subroutine sub_runtime(s, n, d)
        integer, intent(in) :: n
        type(t), intent(in) :: s(n)
        type(t), intent(out) :: d(2,2)
        d = reshape(s, [2, 2])
    end subroutine sub_runtime
end program arrays_reshape_65
