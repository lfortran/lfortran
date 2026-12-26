! Formatted READ from an internal file whose later items use the variable of an
! implied-do loop in an operand that may be evaluated before the statement: the
! value is that after the loop, wherever the statement is.
module read_formatted_dependent_06_m
    implicit none
    type :: t
        integer :: p
    end type
    integer :: nm
contains
    integer function get_nm()
        get_nm = nm
    end function
    integer function f(k)
        integer, intent(in) :: k
        f = k
    end function
    integer function g(x)
        type(t), intent(in) :: x
        g = x%p
    end function
end module

program read_formatted_dependent_06
    use read_formatted_dependent_06_m
    implicit none
    integer :: l(3), l0(4) = [1, 2, 3, 4], i, k, n, m, a(6)
    integer, target :: kt
    integer, pointer :: kp
    integer, allocatable :: ka
    character(20) :: s = ' 1 2 3 4 5 6'
    character(6) :: ds
    integer :: e1, e2
    equivalence (e1, e2)

    ! A format defined later, with bounds that change
    do i = 1, 2
        a = 0
        k = 1
        n = i
        read(s, 40) (l(k), k=1,n), a(count(l0 <= k))
        if (count(a /= 0) /= 1 .or. a(n+1) /= n+1) error stop 1
    end do
    block
        integer :: kk
        a = 0
        kk = 1
        n = 2
        read(s, 40) (l(kk), kk=1,n), a(count(l0 <= kk))
        if (any(a /= [0, 0, 3, 0, 0, 0])) error stop 2
    end block
    40 format(6i2)
    ! Bounds with a function that is not pure
    n = 2
    a = 0
    k = 1
    read(s, '(6i2)') (l(k), k=1,f(n)), a(count(l0 <= k)), m
    if (any(a /= [0, 0, 3, 0, 0, 0]) .or. m /= 4) error stop 3
    a = 0
    k = 1
    read(s, '(6i2)') (l(k), k=f(1),n), a(1:count(l0 <= k))
    if (any(a /= [3, 4, 5, 0, 0, 0])) error stop 4
    ! An increment
    a = 0
    k = 1
    read(s, '(6i2)') (l(k), k=3,1,-n), a(count(l0 <= k+3))
    if (any(a /= [0, 3, 0, 0, 0, 0])) error stop 5
    ! A structure constructor
    a = 0
    k = 1
    read(s, '(6i2)') (l(k), k=1,n), a(g(t(k)))
    if (any(a /= [0, 0, 3, 0, 0, 0])) error stop 6
    ! A pointer and an allocatable loop variable
    kt = 0
    kp => kt
    allocate(ka)
    n = 2
    l = 0
    read(s, '(6i2)') (l(kp), kp=1,n)
    if (any(l /= [1, 2, 0]) .or. kt /= 3) error stop 7
    a = 0
    ka = 1
    read(s, '(6i2)') (l(ka), ka=1,n), a(count(l0 <= ka))
    if (any(a /= [0, 0, 3, 0, 0, 0]) .or. ka /= 3) error stop 8
    ! A pointer as the start of the loop
    kt = 1
    a = 0
    k = 1
    read(s, '(6i2)') (l(k), k=kp,n), a(count(l0 <= k))
    if (any(a /= [0, 0, 3, 0, 0, 0])) error stop 9
    ! A later item changes the bound: through a function, a pointer and
    ! storage association
    do i = 1, 6
        ds(i:i) = achar(i)
    end do
    nm = 2
    a = 0
    k = 1
    read(s, '(6i2)') (l(k), k=1,get_nm()), nm, a(ichar(ds(k:k)))
    if (nm /= 3 .or. any(a /= [0, 0, 4, 0, 0, 0])) error stop 10
    kt = 2
    a = 0
    k = 1
    read(s, '(6i2)') (l(k), k=1,kt), kp, a(ichar(ds(k:k)))
    if (kt /= 3 .or. any(a /= [0, 0, 4, 0, 0, 0])) error stop 11
    e1 = 2
    a = 0
    k = 1
    read(s, '(6i2)') (l(k), k=1,e1), e2, a(ichar(ds(k:k)))
    if (e1 /= 3 .or. any(a /= [0, 0, 4, 0, 0, 0])) error stop 12
    print *, "ok"
end program
