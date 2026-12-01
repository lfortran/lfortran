! The WHERE block of a construct runs on all elements before its ELSEWHERE
! block starts, also when the two blocks use other sections of one array.
module where_23_mod
    implicit none
    type :: where_23_t
        integer :: a(4)
    end type
contains
    subroutine shift_where_positive(dst, n)
        integer, intent(inout) :: dst(:)
        integer, intent(in) :: n
        where (dst(1:n-1) > 0)
            dst(1:n-1) = 0
        elsewhere
            dst(2:n) = 5
        end where
    end subroutine

    subroutine shift_real(dst, flag)
        real, intent(inout) :: dst(:)
        logical, intent(in) :: flag(:)
        where (flag)
            dst(1:size(flag)) = 1.5
        elsewhere
            dst(2:size(flag)+1) = 2.5
        end where
    end subroutine
end module

program where_23
    use where_23_mod
    implicit none
    integer :: dst(4), y(3), a(5), b(4), m2d(3, 2), d(4)
    integer, allocatable :: e(:)
    integer, target :: t(4)
    integer, pointer :: p(:)
    logical :: flag(3), m1(3), m2(3), mask2d(2, 2), outer(3)
    real :: r(4)
    character(len=2) :: c(4)
    type(where_23_t) :: s

    ! The issue: the ELSEWHERE block writes dst(3), which the WHERE block
    ! writes later in one loop.
    dst = 0
    flag = [.true., .false., .true.]
    where (flag)
        dst(1:3) = 1
    elsewhere
        dst(2:4) = 2
    end where
    if (any(dst /= [1, 0, 2, 0])) error stop 1

    dst = 0
    where (flag)
        dst(2:4) = 1
    elsewhere
        dst(1:3) = 2
    end where
    if (any(dst /= [0, 2, 0, 1])) error stop 2

    ! The mask reads the array the blocks write.
    dst = [1, 0, 1, 0]
    where (dst(1:3) > 0)
        dst(1:3) = 0
    elsewhere
        dst(2:4) = 5
    end where
    if (any(dst /= [0, 0, 5, 0])) error stop 3

    dst = [1, 0, 1, 0]
    where (dst(2:4) == 0)
        dst(1:3) = 7
    elsewhere
        dst(2:4) = 5
    end where
    if (any(dst /= [7, 0, 5, 0])) error stop 4

    ! Masked ELSEWHERE blocks, the second mask reads what the first block writes.
    a = 0
    m1 = [.true., .false., .false.]
    m2 = [.false., .true., .false.]
    where (m1)
        a(1:3) = 1
    elsewhere (m2)
        a(2:4) = 2
    elsewhere
        a(3:5) = 3
    end where
    if (any(a /= [1, 0, 2, 0, 3])) error stop 5

    a = 0
    where (m1)
        a(1:3) = 1
    elsewhere (a(2:4) == 0)
        a(3:5) = 2
    elsewhere
        a(1:3) = 3
    end where
    if (any(a /= [1, 0, 0, 2, 2])) error stop 6

    a = 0
    m1 = [.false., .true., .false.]
    m2 = [.true., .false., .false.]
    where (m1)
        a(1:3) = 9
    elsewhere (m2)
        a(1:3) = 1
    elsewhere
        a(2:4) = 2
    end where
    if (any(a /= [1, 9, 0, 2, 0])) error stop 7

    ! One block reads a section of an array the other block writes.
    dst = 0
    y = -1
    where (flag)
        dst(1:3) = 1
    elsewhere
        y = dst(2:4) + 10
    end where
    if (any(dst /= [1, 0, 1, 0])) error stop 8
    if (any(y /= [-1, 11, -1])) error stop 9

    b = [1, 2, 3, 4]
    d = 0
    where (flag)
        d(2:4) = b(1:3)
    elsewhere
        b(2:4) = 50
    end where
    if (any(b /= [1, 2, 50, 4])) error stop 10
    if (any(d /= [0, 1, 0, 3])) error stop 11

    ! Rank 2.
    m2d = 0
    mask2d = reshape([.true., .false., .false., .true.], [2, 2])
    where (mask2d)
        m2d(1:2, :) = 1
    elsewhere
        m2d(2:3, :) = 2
    end where
    if (any(m2d /= reshape([1, 0, 2, 0, 2, 0], [3, 2]))) error stop 12

    ! Assumed-shape and allocatable arrays.
    d = [1, 0, 1, 0]
    call shift_where_positive(d, 4)
    if (any(d /= [0, 0, 5, 0])) error stop 13

    allocate(e(6))
    e = [0, 1, 0, 1, 0, 1]
    where (e(1:5) > 0)
        e(1:5) = 0
    elsewhere
        e(2:6) = 5
    end where
    if (any(e /= [0, 5, 0, 5, 0, 5])) error stop 14

    r = 0
    call shift_real(r, [.true., .false., .true.])
    if (any(abs(r - [1.5, 0.0, 2.5, 0.0]) > 1e-6)) error stop 15

    ! A component, a character array, a pointer to the array.
    s%a = 0
    where (flag)
        s%a(1:3) = 1
    elsewhere
        s%a(2:4) = 2
    end where
    if (any(s%a /= [1, 0, 2, 0])) error stop 16

    c = 'zz'
    where (flag)
        c(1:3) = 'aa'
    elsewhere
        c(2:4) = 'bb'
    end where
    if (any(c /= ['aa', 'zz', 'bb', 'zz'])) error stop 17

    t = 0
    p => t
    where (flag)
        t(1:3) = 1
    elsewhere
        p(2:4) = 2
    end where
    if (any(t /= [1, 0, 2, 0])) error stop 18

    ! A WHERE construct inside another one.
    dst = 0
    outer = .true.
    where (outer)
        where (flag)
            dst(1:3) = 1
        elsewhere
            dst(2:4) = 2
        end where
    end where
    if (any(dst /= [1, 0, 2, 0])) error stop 19

    ! Blocks that write the same sections still share one loop.
    b = [1, -2, 3, -4]
    where (b > 0)
        b = -b
    elsewhere
        b = 10 * b
    end where
    if (any(b /= [-1, -20, -3, -40])) error stop 20

    print *, "OK"
end program
