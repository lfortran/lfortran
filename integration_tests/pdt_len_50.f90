! Assignment of structure constructors to allocatables with deferred lengths
! (7.5.10, 10.2.1.3): allocation on assignment, reallocation when the
! constructor's length differs, and an array constructor with a derived-type
! type-spec, [t(2) :: u, v, w], assigned to an allocatable array. The
! constructor's length may be a runtime value.
module pdt_len_50_m
    implicit none
    type :: pair(n)
        integer, len :: n
        real :: x(n)
        character(len=n) :: tag
    end type
contains
    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function
end module

program pdt_len_50
    use pdt_len_50_m
    implicit none
    type(pair(:)), allocatable :: a, list(:)
    type(pair(2)) :: u, v, w
    integer :: m

    a = pair(2)([1.0, 2.0], "ab")
    if (a%n /= 2 .or. any(a%x /= [1.0, 2.0]) .or. a%tag /= "ab") error stop "a = pair(2)"

    a = pair(n=4)(x=[4.0, 3.0, 2.0, 1.0], tag="wxyz")
    if (a%n /= 4 .or. a%x(1) /= 4.0 .or. a%tag /= "wxyz") error stop "a = pair(4)"

    m = rt(3)
    a = pair(m)([real :: 7, 8, 9], "mmm")
    if (a%n /= 3 .or. a%x(3) /= 9.0 .or. a%tag /= "mmm") error stop "a = pair(m)"

    u = pair(2)([1.0, 1.0], "uu")
    v = pair(2)([2.0, 2.0], "vv")
    w = pair(2)([3.0, 3.0], "ww")
    list = [pair(2) :: u, v, w]
    if (size(list) /= 3 .or. list(1)%n /= 2) error stop "list = [pair(2) :: ...]"
    if (list(2)%tag /= "vv" .or. list(3)%x(2) /= 3.0) error stop "list values"

    list = [pair(1) :: pair(1)([5.0], "a"), pair(1)([6.0], "b")]
    if (size(list) /= 2 .or. list(2)%n /= 1) error stop "list reallocated"
    if (list(2)%x(1) /= 6.0 .or. list(1)%tag /= "a") error stop "list values 2"

    ! Scalar constructor broadcast to the allocated array, new length
    list = pair(3)([0.5, 0.5, 0.5], "zzz")
    if (size(list) /= 2 .or. list(1)%n /= 3) error stop "broadcast"
    if (list(2)%tag /= "zzz" .or. sum(list(1)%x) /= 1.5) error stop "broadcast values"
    print *, "ok"
end program
