module where_35_mod
    implicit none
contains

    subroutine copy_masked(n, mask, a, b)
        integer, intent(in) :: n
        logical(kind=1), intent(in) :: mask(n)
        real, intent(inout) :: a(n)
        real, intent(in) :: b(n)
        where (mask(:))
            a(:) = b(:)
        end where
    end subroutine copy_masked

    subroutine copy_not_masked(n, mask, a, b)
        integer, intent(in) :: n
        logical(kind=1), intent(in) :: mask(n)
        real, intent(inout) :: a(n)
        real, intent(in) :: b(n)
        where (.not. mask(:))
            a(:) = b(:)
        end where
    end subroutine copy_not_masked

    pure function twice(x) result(y)
        real, intent(in) :: x(:)
        real :: y(size(x))
        y = 2.0 * x
    end function twice

    pure function make_mask1(x) result(m)
        real, intent(in) :: x(:)
        logical(kind=1) :: m(size(x))
        m = logical(x > 0.0, kind=1)
    end function make_mask1

    subroutine nested_array_call_mixed(m1, m4, a, out1, out2)
        logical(kind=1), intent(in) :: m1(:)
        logical(kind=4), intent(in) :: m4(:)
        real, intent(in) :: a(:)
        real, intent(out) :: out1(size(a)), out2(size(a))
        out1 = -9.0
        out2 = -9.0

        ! Outer logical(1), inner logical(4) with nonelemental array call
        where (m1)
            where (m4)
                out1 = twice(a)
            elsewhere
                out1 = -1.0
            end where
        elsewhere (a > 2.5)
            out1 = twice(a) + 1.0
        elsewhere
            out1 = 0.0
        end where

        ! Outer logical(4), inner logical(1) with nonelemental array call
        where (m4)
            where (m1)
                out2 = twice(a)
            elsewhere
                out2 = -2.0
            end where
        elsewhere (.not. m1)
            out2 = twice(a) + 2.0
        elsewhere
            out2 = 5.0
        end where
    end subroutine nested_array_call_mixed

end module where_35_mod

program where_35
    use where_35_mod
    implicit none

    logical(kind=1) :: m1(4), m1_2d(2, 2)
    logical(kind=2) :: m2(4)
    logical(kind=4) :: m4(4)
    logical(kind=8) :: m8(4)
    logical(kind=1), allocatable :: m1_alloc(:)
    integer :: ia(4)
    real :: a(4), b(4), out1(4), out2(4), mat(2, 2)

    m1 = [.true._1, .false._1, .true._1, .false._1]
    m2 = [.false._2, .true._2, .false._2, .false._2]
    m4 = [.true._4, .true._4, .false._4, .false._4]
    m8 = [.false._8, .false._8, .true._8, .true._8]

    ! 1. Subroutine with logical(1) array section mask and .not. mask(:)
    a = [1.0, 2.0, 3.0, 4.0]
    b = [10.0, 20.0, 30.0, 40.0]
    call copy_masked(4, m1, a, b)
    if (any(a /= [10.0, 2.0, 30.0, 4.0])) error stop 1

    a = [1.0, 2.0, 3.0, 4.0]
    call copy_not_masked(4, m1, a, b)
    if (any(a /= [1.0, 20.0, 3.0, 40.0])) error stop 2

    ! 2. Single-statement WHERE with logical(1), logical(2), logical(4), logical(8)
    ia = [1, 2, 3, 4]
    where (m1) ia = ia + 10
    if (any(ia /= [11, 2, 13, 4])) error stop 3

    ia = [1, 2, 3, 4]
    where (m2) ia = ia + 20
    if (any(ia /= [1, 22, 3, 4])) error stop 4

    ia = [1, 2, 3, 4]
    where (m4) ia = ia + 40
    if (any(ia /= [41, 42, 3, 4])) error stop 5

    ia = [1, 2, 3, 4]
    where (m8) ia = ia + 80
    if (any(ia /= [1, 2, 83, 84])) error stop 6

    ia = [1, 2, 3, 4]
    where (.not. m8) ia = ia + 100
    if (any(ia /= [101, 102, 3, 4])) error stop 7

    ! 3. Block WHERE / ELSEWHERE(mask) / ELSEWHERE with mixed logical kinds
    ia = 0
    where (m1)
        ia = 1
    elsewhere (m2)
        ia = 2
    elsewhere (m8)
        ia = 8
    elsewhere
        ia = -1
    end where
    if (any(ia /= [1, 2, 1, 8])) error stop 8

    ! 4. Nested WHERE with mixed logical kinds
    ia = 0
    where (m1)
        where (m4)
            ia = 14
        elsewhere (m8)
            ia = 18
        elsewhere
            ia = 10
        end where
    elsewhere
        where (.not. m2)
            ia = 20
        elsewhere
            ia = 22
        end where
    end where
    if (any(ia /= [14, 22, 18, 20])) error stop 9

    ! 5. Nested WHERE / ELSEWHERE with mixed kinds and nonelemental array calls
    a = [1.0, 2.0, 3.0, 4.0]
    call nested_array_call_mixed(m1, m4, a, out1, out2)
    ! m1 = [T, F, T, F], m4 = [T, T, F, F], a = [1, 2, 3, 4]
    ! out1:
    !   1: m1=T, m4=T -> 2*1 = 2.0
    !   2: m1=F, a>2.5=F -> 0.0
    !   3: m1=T, m4=F -> -1.0
    !   4: m1=F, a>2.5=T -> 2*4+1 = 9.0
    if (any(out1 /= [2.0, 0.0, -1.0, 9.0])) error stop 10
    ! out2:
    !   1: m4=T, m1=T -> 2*1 = 2.0
    !   2: m4=T, m1=F -> -2.0
    !   3: m4=F, .not.m1=F -> 5.0
    !   4: m4=F, .not.m1=T -> 2*4+2 = 10.0
    if (any(out2 /= [2.0, -2.0, 5.0, 10.0])) error stop 11

    ! 6. Allocatable logical(1) mask, 2D logical(1) mask, array constant, and function result
    allocate(m1_alloc(4))
    m1_alloc = m1
    ia = [1, 2, 3, 4]
    where (m1_alloc)
        ia = ia * 3
    elsewhere
        ia = -ia
    end where
    if (any(ia /= [3, -2, 9, -4])) error stop 12

    m1_2d = reshape([.true._1, .false._1, .false._1, .true._1], [2, 2])
    mat = 0.0
    where (m1_2d)
        mat = 7.0
    elsewhere
        mat = -7.0
    end where
    if (mat(1, 1) /= 7.0 .or. mat(2, 1) /= -7.0 .or. &
        mat(1, 2) /= -7.0 .or. mat(2, 2) /= 7.0) error stop 13

    ia = [1, 2, 3, 4]
    where ([.false._1, .true._1, .false._1, .true._1]) ia = 99
    if (any(ia /= [1, 99, 3, 99])) error stop 14

    a = [-1.0, 2.0, -3.0, 4.0]
    b = 0.0
    where (make_mask1(a)) b = a
    if (any(b /= [0.0, 2.0, 0.0, 4.0])) error stop 15

    print *, "ok"
end program where_35
