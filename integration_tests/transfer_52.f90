! Scalar transfer assigned into a character array element (#19526).
program transfer_52
    use iso_fortran_env, only: int8
    implicit none

    integer(8) :: x8
    integer(4) :: c, c1
    integer(int8) :: b(5)
    integer(int8), allocatable :: ab(:)
    character(1) :: w1(2)
    character(4) :: w4(3), padded(2)
    character(2) :: w2(3), lb(-1:1), mat(2, 2)
    character(5) :: s(2)

    ! 1. Minimal case: scalar integer(4) -> character(1) array element (index > 1)
    c1 = transfer('ABCD', 0_4)
    w1 = '.'
    w1(2) = transfer(c1, w1(2))
    if (w1(1) /= '.' .or. w1(2) /= 'A') error stop 1

    ! 2. Scalar integer(8)/integer(4) larger than character(4)/character(2) element
    x8 = transfer('abcdefgh', 0_8)
    c = transfer('abcd', 0_4)
    w4 = '....'
    w2 = '..'
    w4(3) = transfer(x8, w4(3))
    w2(3) = transfer(c, w2(3))
    if (w4(1) /= '....' .or. w4(2) /= '....' .or. w4(3) /= 'abcd') error stop 2
    if (w2(1) /= '..' .or. w2(2) /= '..' .or. w2(3) /= 'ab') error stop 3

    ! 3. integer(int8) array -> character(5) array element
    s = '-----'
    b = transfer('world', b)
    s(2) = transfer(b, s(2))
    if (s(1) /= '-----' .or. s(2) /= 'world') error stop 4

    ! 4. Runtime-length character(n) array element with integer(1) array source
    call test_runtime_len(3)

    ! 5. Non-default lower bound character array element
    lb = '..'
    lb(0) = transfer(c, lb(0))
    if (lb(-1) /= '..' .or. lb(0) /= 'ab' .or. lb(1) /= '..') error stop 5

    ! 6. 2D character array element
    mat = '..'
    mat(2, 2) = transfer(c, mat(2, 2))
    if (mat(1, 1) /= '..' .or. mat(2, 1) /= '..' .or. &
        mat(1, 2) /= '..' .or. mat(2, 2) /= 'ab') error stop 6

    ! 7. Shorter mold assigned to longer character array element (space padding)
    padded = 'xxxx'
    padded(2) = transfer(c, '  ')
    if (padded(1) /= 'xxxx' .or. padded(2) /= 'ab  ') error stop 7

    ! 8. Allocatable integer(int8) array source -> character(5) array element
    allocate(ab(5))
    ab = transfer('hello', [0_int8])
    s(2) = transfer(ab, s(2))
    if (s(1) /= '-----' .or. s(2) /= 'hello') error stop 8
    deallocate(ab)

    print *, "ok"
contains
    subroutine test_runtime_len(n)
        integer, intent(in) :: n
        character(n) :: d(2)
        integer(1) :: b3(3)
        b3 = [65_1, 66_1, 67_1]
        d = '...'
        d(2) = transfer(b3, d(2))
        if (d(1) /= '...' .or. d(2) /= 'ABC') error stop 9
    end subroutine test_runtime_len
end program transfer_52
