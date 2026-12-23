! Formatted READ from an internal file of an array section that uses the
! variable of an implied-do loop before it: the section is evaluated after the
! loop, whatever the form of its subscripts, bounds and stride.
module read_formatted_dependent_05_m
    implicit none
contains
    integer function f(k)
        integer, intent(in) :: k
        f = k
    end function
end module

program read_formatted_dependent_05
    use read_formatted_dependent_05_m
    implicit none
    integer :: l(2), l0(2), j, n, k, st, a(6)
    integer, allocatable :: b(:,:)
    complex :: z(4)
    character(20) :: s

    allocate(b(3,4))
    s = ' 1 2 3 4 5 6'
    n = 2
    ! A stride known only at run time
    st = 1
    a = 0
    k = 1
    read(s, '(6i2)') (l(k), k=1,n), a(1:k:st)
    if (any(l /= [1, 2]) .or. any(a /= [3, 4, 5, 0, 0, 0])) error stop 1
    ! A negative stride
    a = 0
    k = 1
    read(s, '(6i2)') (l(k), k=1,n), a(k:1:-1)
    if (any(a /= [5, 4, 3, 0, 0, 0])) error stop 2
    ! A function that is not pure
    a = 0
    k = 1
    read(s, '(6i2)') (l(k), k=1,n), a(1:f(k))
    if (any(a /= [3, 4, 5, 0, 0, 0])) error stop 3
    ! Subscripts that inquire about the array itself
    b = 0
    k = 1
    read(s, '(6i2)') (l(k), k=1,n), b(ubound(b,1),1:k)
    if (any(b(3,:) /= [3, 4, 5, 0]) .or. any(b(:2,:) /= 0)) error stop 4
    b = 0
    k = 1
    read(s, '(6i2)') (l(k), k=1,n), b(size(b,1),1:k)
    if (any(b(3,:) /= [3, 4, 5, 0]) .or. any(b(:2,:) /= 0)) error stop 5
    ! An array function of a section that uses the variable
    a = 0
    k = 1
    read(s, '(6i2)') (l(k), k=1,n), a(sum(l(1:k-1)):5)
    if (any(a /= [0, 0, 3, 4, 5, 0])) error stop 6
    a = 0
    k = 1
    read(s, '(6i2)') (l(k), k=1,n), a(sum(l(1:k-1)))
    if (any(a /= [0, 0, 3, 0, 0, 0])) error stop 7
    ! Array and character operands that use the variable
    l0 = [1, 2]
    a = 0
    k = 1
    read(s, '(6i2)') (l(k), k=1,n), a(count(l0 < k))
    if (any(a /= [0, 3, 0, 0, 0, 0])) error stop 8
    a = 0
    k = 1
    l0 = [1, 3]
    read(s, '(6i2)') (l(k), k=1,n), a(findloc(l0, k, 1))
    if (any(a /= [0, 3, 0, 0, 0, 0])) error stop 9
    a = 0
    k = 1
    read(s, '(6i2)') (l(k), k=1,n), a(len(repeat('x', k)))
    if (any(a /= [0, 0, 3, 0, 0, 0])) error stop 10
    ! The variable of a loop whose bounds use that of another one
    l0 = [1, 1]
    a = 0
    b = 0
    k = 1
    j = 1
    s = ' 1 2 3 4 5 6 7'
    read(s, '(7i2)') (l(k), k=1,n), (a(j), j=1,k), b(sum(l0(1:j-3))+1,1)
    if (any(a /= [3, 4, 5, 0, 0, 0]) .or. any(b(:,1) /= [0, 6, 0])) error stop 11
    ! A variable of two loops
    a = 0
    b = 0
    k = 1
    read(s, '(7i2)') (l(k), k=1,n), (a(k), k=1,1+n), b(sum(l0(1:k-3)),2)
    if (any(a /= [3, 4, 5, 0, 0, 0]) .or. any(b(:,2) /= [6, 0, 0])) error stop 12
    ! The real parts of a section
    z = (0, 9)
    k = 1
    s = ' 1 22.03.04.0'
    read(s, '(2i2,3f3.1)') (l(k), k=1,n), z(1:k)%re
    if (any(real(z) /= [2.0, 3.0, 4.0, 0.0]) .or. any(aimag(z) /= 9)) error stop 13
    print *, "ok"
end program
