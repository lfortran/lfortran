! The WHERE block runs on all elements before the ELSEWHERE block starts.
module where_23_mod
    implicit none
    integer :: ncalls = 0
contains
    impure elemental logical function odd(x)
        integer, intent(in) :: x
        ncalls = ncalls + 1
        odd = mod(x, 2) == 1
    end function
end module

program where_23
    use where_23_mod
    implicit none
    integer :: dst(4), a(5), m2d(3, 2)
    integer, target :: t(4)
    integer, pointer :: p(:)
    logical :: flag(3), m1(3), m2(3), mask2d(2, 2), outer(3)

    dst = 0
    flag = [.true., .false., .true.]
    where (flag)
        dst(1:3) = 1
    elsewhere
        dst(2:4) = 2
    end where
    if (any(dst /= [1, 0, 2, 0])) error stop 1

    ! The mask reads the array the blocks write.
    dst = [1, 0, 1, 0]
    where (dst(1:3) > 0)
        dst(1:3) = 0
    elsewhere
        dst(2:4) = 5
    end where
    if (any(dst /= [0, 0, 5, 0])) error stop 2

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
    if (any(a /= [1, 0, 2, 0, 3])) error stop 3

    ! The second mask reads what the first block writes.
    a = 0
    where (m1)
        a(1:3) = 1
    elsewhere (a(2:4) == 0)
        a(3:5) = 2
    elsewhere
        a(1:3) = 3
    end where
    if (any(a /= [1, 0, 0, 2, 2])) error stop 4

    m2d = 0
    mask2d = reshape([.true., .false., .false., .true.], [2, 2])
    where (mask2d)
        m2d(1:2, :) = 1
    elsewhere
        m2d(2:3, :) = 2
    end where
    if (any(m2d /= reshape([1, 0, 2, 0, 2, 0], [3, 2]))) error stop 5

    t = 0
    p => t
    where (flag)
        t(1:3) = 1
    elsewhere
        p(2:4) = 2
    end where
    if (any(t /= [1, 0, 2, 0])) error stop 6

    dst = 0
    outer = .true.
    where (outer)
        where (flag)
            dst(1:3) = 1
        elsewhere
            dst(2:4) = 2
        end where
    end where
    if (any(dst /= [1, 0, 2, 0])) error stop 7

    ! An impure elemental mask is called once per element.
    dst = 0
    where (odd([1, 2, 3]))
        dst(1:3) = 1
    elsewhere
        dst(2:4) = 2
    end where
    if (any(dst /= [1, 0, 2, 0])) error stop 8
    if (ncalls /= 3) error stop 9

    print *, "OK"
end program
