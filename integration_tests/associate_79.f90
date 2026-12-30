! Associate names for sections and other selectors in one construct: only the
! descriptor of a section is defined completely by the association
module associate_79_m
    implicit none
    type :: t
        integer :: i = 0
        real :: v(4) = 1
    end type
    integer, target :: a(10) = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
    character(3) :: c(4) = ["abc", "def", "ghi", "jkl"]
    type(t) :: x(5)
    class(t), allocatable :: y(:)
contains
    recursive integer function f(n) result(r)
        integer, intent(in) :: n
        associate (w => a(n:n+2), e => a(5:4), k => a([1, 3]), u => c(2:3), &
                q => x(2:4), g => y(2:), h => a(1:9:2))
            r = 0
            if (size(e) /= 0 .or. size(h) /= 5 .or. h(5) /= 9) error stop 1
            if (size(k) /= 2 .or. k(2) /= 3) error stop 2
            if (u(2) /= "ghi" .or. len(u) /= 3) error stop 3
            if (lbound(w, 1) /= 1 .or. ubound(w, 1) /= 3) error stop 4
            q(1)%i = q(1)%i + 1
            g(1)%i = g(1)%i + 2
            if (n < 4) r = f(n + 1)
            r = r*10 + w(1)
            associate (v => w(2:3), ww => w)
                if (v(1) /= n + 1 .or. ww(3) /= n + 2) error stop 5
            end associate
        end associate
    end function
end module
program associate_79
    use associate_79_m
    implicit none
    integer :: i
    allocate(y(3))
    if (f(1) /= 4321) error stop 6
    if (x(2)%i /= 4 .or. y(2)%i /= 8) error stop 7
    do i = 1, 3
        associate (z => a(i:i+1))
            if (i == 2) cycle
            z = z + 1
        end associate
    end do
    if (any(a(1:5) /= [2, 3, 4, 5, 5])) error stop 8
    deallocate(y)
end program
