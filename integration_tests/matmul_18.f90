program matmul_18
    use iso_fortran_env, only: sp => real32, dp => real64, i32 => int32, i64 => int64
    implicit none

    ! Compile-time (parameter) mixed-kind matmul
    real(sp), parameter :: pa_r4(2, 2) = reshape([1.0_sp, 2.0_sp, 3.0_sp, 4.0_sp], [2, 2])
    real(dp), parameter :: px_r8(2) = [1.0_dp, 2.0_dp]
    real(dp), parameter :: py_r4_r8(2) = matmul(pa_r4, px_r8)

    real(dp), parameter :: pa_r8_c(1, 1) = reshape([1.0_dp + 1.0e-10_dp], [1, 1])
    complex(sp), parameter :: pb_c4(1) = [(1.0_sp, 0.0_sp)]
    complex(dp), parameter :: pc_r8_c4(1) = matmul(pa_r8_c, pb_c4)

    integer(i64), parameter :: pa_i8(2, 2) = reshape([10000000000_i64, 20000000000_i64, 30000000000_i64, 40000000000_i64], [2, 2])
    integer(i32), parameter :: px_i4(2) = [1_i32, 2_i32]
    integer(i64), parameter :: py_i8_i4(2) = matmul(pa_i8, px_i4)

    logical(1), parameter :: pa_l1(2, 2) = reshape([.true._1, .false._1, .false._1, .true._1], [2, 2])
    logical(4), parameter :: px_l4(2) = [.true._4, .false._4]
    logical(4), parameter :: py_l1_l4(2) = matmul(pa_l1, px_l4)

    complex(sp), parameter :: pa_c4(1, 1) = reshape([(1.0_sp, 2.0_sp)], [1, 1])
    complex(dp), parameter :: pb_c8(1) = [(3.0_dp, -1.0_dp)]
    complex(dp), parameter :: pc_c4_c8(1) = matmul(pa_c4, pb_c8)

    ! Runtime variables
    real(sp) :: a_r4(2, 2), b_r4(2, 2), v_r4(2), pos(3, 2)
    real(dp) :: a_r8(2, 2), b_r8(2, 2), v_r8(2), r_r8_v(2), r_r8_m(2, 2)
    real(dp) :: hinv(3, 3), s1(3), a1_r8(1, 1)
    integer(i32) :: a_i4(2, 2), v_i4(2)
    integer(i64) :: a_i8(2, 2), v_i8(2), r_i8_v(2), r_i8_m(2, 2)
    complex(sp) :: a_c4(2, 2), v_c4(2), b1_c4(1)
    complex(dp) :: a_c8(2, 2), v_c8(2), r_c8_v(2), r_c8_m(2, 2), c1_c8(1)
    logical(1) :: a_l1(2, 2), v_l1(2)
    logical(4) :: a_l4(2, 2), v_l4(2), r_l4_v(2)
    real(sp) :: r_r4_v(2)
    complex(sp) :: r_c4_v(2)

    ! Check parameter results (note: gfortran 15 has a bug in kind() of
    ! compile-time folded matmul when arg1 has smaller kind than arg2, so we
    ! check values here and check kind() on runtime matmul below)
    if (any(abs(py_r4_r8 - [7.0_dp, 10.0_dp]) > 1.0e-12_dp)) error stop 2

    if (abs(real(pc_r8_c4(1), dp) - (1.0_dp + 1.0e-10_dp)) > 1.0e-15_dp) error stop 4

    if (kind(matmul(pa_i8, px_i4)) /= i64) error stop 5
    if (any(py_i8_i4 /= [70000000000_i64, 100000000000_i64])) error stop 6

    if (.not. py_l1_l4(1) .or. py_l1_l4(2)) error stop 8

    if (abs(pc_c4_c8(1) - (5.0_dp, 5.0_dp)) > 1.0e-12_dp) error stop 10

    ! Runtime: real(8) x real(4) (matrix-vector with slice, matrix-matrix, vector-matrix)
    hinv = 1.0_dp
    pos = 2.0_sp
    s1 = matmul(hinv, pos(:, 1))
    if (kind(matmul(hinv, pos(:, 1))) /= dp) error stop 11
    if (any(abs(s1 - 6.0_dp) > 1.0e-12_dp)) error stop 12

    a_r4 = reshape([1.0_sp, 2.0_sp, 3.0_sp, 4.0_sp], [2, 2])
    b_r4 = reshape([5.0_sp, 6.0_sp, 7.0_sp, 8.0_sp], [2, 2])
    v_r4 = [1.0_sp, 2.0_sp]
    a_r8 = reshape([1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp], [2, 2])
    b_r8 = reshape([5.0_dp, 6.0_dp, 7.0_dp, 8.0_dp], [2, 2])
    v_r8 = [1.0_dp, 2.0_dp]

    ! real(4) matrix x real(8) vector
    if (kind(matmul(a_r4, v_r8)) /= dp) error stop 13
    r_r8_v = matmul(a_r4, v_r8)
    if (any(abs(r_r8_v - [7.0_dp, 10.0_dp]) > 1.0e-12_dp)) error stop 14

    ! real(8) matrix x real(4) matrix
    if (kind(matmul(a_r8, b_r4)) /= dp) error stop 15
    r_r8_m = matmul(a_r8, b_r4)
    if (any(abs(r_r8_m - reshape([23.0_dp, 34.0_dp, 31.0_dp, 46.0_dp], [2, 2])) > 1.0e-12_dp)) error stop 16

    ! real(4) vector x real(8) matrix
    if (kind(matmul(v_r4, b_r8)) /= dp) error stop 17
    r_r8_v = matmul(v_r4, b_r8)
    if (any(abs(r_r8_v - [17.0_dp, 23.0_dp]) > 1.0e-12_dp)) error stop 18

    ! real(8) vector x real(4) matrix
    if (kind(matmul(v_r8, b_r4)) /= dp) error stop 19
    r_r8_v = matmul(v_r8, b_r4)
    if (any(abs(r_r8_v - [17.0_dp, 23.0_dp]) > 1.0e-12_dp)) error stop 20

    ! integer(4) x integer(8) and integer(8) x integer(4)
    a_i4 = reshape([1_i32, 2_i32, 3_i32, 4_i32], [2, 2])
    v_i4 = [1_i32, 2_i32]
    a_i8 = reshape([1_i64, 2_i64, 3_i64, 4_i64], [2, 2])
    v_i8 = [10000000000_i64, 20000000000_i64]

    if (kind(matmul(a_i4, v_i8)) /= i64) error stop 21
    r_i8_v = matmul(a_i4, v_i8)
    if (any(r_i8_v /= [70000000000_i64, 100000000000_i64])) error stop 22

    if (kind(matmul(a_i8, a_i4)) /= i64) error stop 23
    r_i8_m = matmul(a_i8, a_i4)
    if (any(r_i8_m /= reshape([7_i64, 10_i64, 15_i64, 22_i64], [2, 2]))) error stop 24

    if (kind(matmul(v_i8, a_i4)) /= i64) error stop 25
    r_i8_v = matmul(v_i8, a_i4)
    if (any(r_i8_v /= [50000000000_i64, 110000000000_i64])) error stop 26

    ! integer x real (both directions and mixed kinds)
    if (kind(matmul(a_i4, v_r8)) /= dp) error stop 27
    r_r8_v = matmul(a_i4, v_r8)
    if (any(abs(r_r8_v - [7.0_dp, 10.0_dp]) > 1.0e-12_dp)) error stop 28

    if (kind(matmul(a_r8, v_i4)) /= dp) error stop 29
    r_r8_v = matmul(a_r8, v_i4)
    if (any(abs(r_r8_v - [7.0_dp, 10.0_dp]) > 1.0e-12_dp)) error stop 30

    if (kind(matmul(a_i8, v_r4)) /= sp) error stop 31
    r_r4_v = matmul(a_i8, v_r4)
    if (any(abs(r_r4_v - [7.0_sp, 10.0_sp]) > 1.0e-6_sp)) error stop 32

    ! real(8) x complex(4) precision check (issue #16000 c3)
    a1_r8 = 1.0_dp + 1.0e-10_dp
    b1_c4 = (1.0_sp, 0.0_sp)
    if (kind(matmul(a1_r8, b1_c4)) /= dp) error stop 33
    c1_c8 = matmul(a1_r8, b1_c4)
    if (abs(real(c1_c8(1), dp) - (1.0_dp + 1.0e-10_dp)) > 1.0e-15_dp) error stop 34

    ! complex(4) x complex(8), complex(8) x complex(4), complex x real, complex x integer
    a_c4 = reshape([(1.0_sp, 1.0_sp), (2.0_sp, 0.0_sp), (0.0_sp, 1.0_sp), (1.0_sp, -1.0_sp)], [2, 2])
    v_c4 = [(1.0_sp, 0.0_sp), (0.0_sp, 1.0_sp)]
    a_c8 = reshape([(1.0_dp, 1.0_dp), (2.0_dp, 0.0_dp), (0.0_dp, 1.0_dp), (1.0_dp, -1.0_dp)], [2, 2])
    v_c8 = [(1.0_dp, 0.0_dp), (0.0_dp, 1.0_dp)]

    if (kind(matmul(a_c4, v_c8)) /= dp) error stop 35
    r_c8_v = matmul(a_c4, v_c8)
    if (any(abs(r_c8_v - [(0.0_dp, 1.0_dp), (3.0_dp, 1.0_dp)]) > 1.0e-12_dp)) error stop 36

    if (kind(matmul(a_c8, a_c4)) /= dp) error stop 37
    r_c8_m = matmul(a_c8, a_c4)
    if (any(abs(r_c8_m - reshape([(0.0_dp, 4.0_dp), (4.0_dp, 0.0_dp), (0.0_dp, 2.0_dp), (0.0_dp, 0.0_dp)], [2, 2])) > 1.0e-12_dp)) error stop 38

    if (kind(matmul(v_c4, a_r8)) /= dp) error stop 39
    r_c8_v = matmul(v_c4, a_r8)
    if (any(abs(r_c8_v - [(1.0_dp, 2.0_dp), (3.0_dp, 4.0_dp)]) > 1.0e-12_dp)) error stop 40

    if (kind(matmul(a_i4, v_c8)) /= dp) error stop 41
    r_c8_v = matmul(a_i4, v_c8)
    if (any(abs(r_c8_v - [(1.0_dp, 3.0_dp), (2.0_dp, 4.0_dp)]) > 1.0e-12_dp)) error stop 42

    if (kind(matmul(a_i8, v_c4)) /= sp) error stop 43
    r_c4_v = matmul(a_i8, v_c4)
    if (any(abs(r_c4_v - [(1.0_sp, 3.0_sp), (2.0_sp, 4.0_sp)]) > 1.0e-6_sp)) error stop 44

    ! logical(1) x logical(4) and logical(4) x logical(1)
    a_l1 = reshape([.true._1, .false._1, .false._1, .true._1], [2, 2])
    v_l1 = [.true._1, .false._1]
    a_l4 = reshape([.true._4, .false._4, .false._4, .true._4], [2, 2])
    v_l4 = [.true._4, .false._4]

    if (kind(matmul(a_l1, v_l4)) /= 4) error stop 45
    r_l4_v = matmul(a_l1, v_l4)
    if (.not. r_l4_v(1) .or. r_l4_v(2)) error stop 46

    if (kind(matmul(v_l4, a_l1)) /= 4) error stop 47
    r_l4_v = matmul(v_l4, a_l1)
    if (.not. r_l4_v(1) .or. r_l4_v(2)) error stop 48

    if (kind(matmul(a_l4, v_l1)) /= 4) error stop 49
    r_l4_v = matmul(a_l4, v_l1)
    if (.not. r_l4_v(1) .or. r_l4_v(2)) error stop 50

    print *, "ok"
end program matmul_18
