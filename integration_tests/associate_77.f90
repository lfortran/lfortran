module associate_77_mod
    implicit none
    type :: t
        real(8), allocatable :: a(:,:), b(:,:)
    end type
contains
    ! Selector is the target itself, reversed or shifted
    subroutine same_variable(g)
        real(8), intent(inout) :: g(:,:)
        associate (p => g(3:1:-1,1))
            g(:,1) = p + 1
        end associate
        associate (p => g(:,2))
            associate (q => p(3:1:-1))
                g(:,2) = 2*q
            end associate
        end associate
    end subroutine
    ! The selector is a component of the variable of the target
    subroutine same_struct(s)
        type(t), intent(inout) :: s
        associate (p => s%a(:,1), q => s%b(:,1))
            s%a(:,1) = p(3:1:-1) + q
            s%b(:,1) = p*q(3:1:-1)
        end associate
    end subroutine
end module

program associate_77
    ! Assignments whose value reads the target in another order through an
    ! associate name or its selector
    use associate_77_mod
    implicit none
    type :: ints
        integer :: v(5), w(5)
    end type
    type(ints) :: s
    type(t) :: c
    integer :: l(5)
    real(8) :: g(3,2), m(4)
    l = [1, 2, 3, 4, 5]
    associate (p => l)
        p(2:4) = l(1:3)
        if (any(l /= [1, 1, 2, 3, 5])) error stop 1
        l = [1, 2, 3, 4, 5]
        p(2:4) = l(1:3) + p(2:4)
        if (any(l /= [1, 3, 5, 7, 5])) error stop 2
        l = [1, 2, 3, 4, 5]
        p(1:4) = p(1:4)*l(2)
        if (any(l /= [2, 4, 6, 8, 5])) error stop 3
        l = [1, 2, 3, 4, 5]
        p = l(5:1:-1) + p
        if (any(l /= 6)) error stop 4
    end associate
    s%v = [1, 2, 3, 4, 5]
    s%w = 10*s%v
    associate (p => s%v(2:5), q => s%w, r => s%v)
        p = p + r(1:4)
        if (any(s%v /= [1, 3, 5, 7, 9])) error stop 5
        p(:) = p(:)*q(2)
        if (any(s%v /= [1, 60, 100, 140, 180])) error stop 6
        s%v = [1, 2, 3, 4, 5]
        p(:) = p(:)*s%v(3)
        if (any(s%v /= [1, 6, 9, 12, 15])) error stop 7
        r(2:) = p(4:1:-1)
        if (any(s%v /= [1, 15, 12, 9, 6])) error stop 8
    end associate
    g = reshape([31, 21, 11, 61, 51, 41], [3, 2])
    call same_variable(g)
    if (any(g(:,1) /= [12, 22, 32])) error stop 12
    if (any(g(:,2) /= [82, 102, 122])) error stop 13
    allocate(c%a(3,1), c%b(3,1))
    c%a(:,1) = [1, 2, 3]
    c%b(:,1) = [10, 20, 30]
    call same_struct(c)
    if (any(c%a(:,1) /= [13, 22, 31])) error stop 14
    if (any(c%b(:,1) /= [390, 440, 310])) error stop 15
    m = [1, 2, 3, 4]
    associate (p => m(1:3))
        m(2:4) = p + m(2:4)
        if (any(m /= [1, 3, 5, 7])) error stop 9
        m(2:4) = p
        if (any(m /= [1, 1, 3, 5])) error stop 10
        if (m(1) > 0) then
            m(2:4) = p*m(4:2:-1)
        end if
        if (any(m /= [1, 5, 3, 3])) error stop 11
    end associate
end program
