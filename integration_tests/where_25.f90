program where_25
    implicit none
    integer, parameter :: imm(4) = [5, 6, 7, 8], mob(4) = [1, 2, 3, 4]
    integer :: imm_var(4), mob_var(4)
    integer :: idx0(0:3), idx1(3), idx2(3)
    real :: rho(3, 10), v(3, 4), delta(3, 10)
    real :: a(10), b(10)

    ! Part 1: 2D ArraySection with parameter vector subscripts in mask, LHS, RHS,
    ! where + elsewhere, and mutating array used in mask
    rho = 1.0
    rho(2, imm) = -2.0
    v = -1.0
    delta = 99.0
    where (rho(:, imm) * v < 0.0)
        delta(:, mob) = abs(rho(:, imm))
        delta(:, imm) = -rho(:, imm)
        rho(:, mob) = rho(:, mob) + abs(rho(:, imm))
        rho(:, imm) = 0.0
    elsewhere
        delta(:, mob) = 0.0
        delta(:, imm) = 0.0
    end where
    if (any(abs(delta(1, mob) - 1.0) > 1e-6)) error stop 1
    if (any(abs(delta(1, imm) + 1.0) > 1e-6)) error stop 2
    if (any(abs(delta(2, mob)) > 1e-6)) error stop 3
    if (any(abs(delta(2, imm)) > 1e-6)) error stop 4
    if (any(abs(rho(1, mob) - 2.0) > 1e-6)) error stop 5
    if (any(abs(rho(1, imm)) > 1e-6)) error stop 6
    if (any(abs(rho(2, imm) + 2.0) > 1e-6)) error stop 7
    if (any(abs(delta(3, mob) - 1.0) > 1e-6)) error stop 8
    if (any(abs(delta(1, 9:10) - 99.0) > 1e-6)) error stop 9

    ! Part 2: Non-parameter runtime vector subscript arrays + masked elsewhere
    imm_var = [8, 7, 6, 5]
    mob_var = [4, 3, 2, 1]
    rho = 1.0
    rho(2, imm_var) = -2.0
    rho(3, imm_var) = 0.0
    delta = -5.0
    where (rho(:, imm_var) > 0.0)
        delta(:, mob_var) = 2.0 * rho(:, imm_var)
    elsewhere (rho(:, imm_var) < 0.0)
        delta(:, mob_var) = -3.0 * rho(:, imm_var)
    elsewhere
        delta(:, mob_var) = 7.0
    end where
    if (any(abs(delta(1, mob_var) - 2.0) > 1e-6)) error stop 10
    if (any(abs(delta(2, mob_var) - 6.0) > 1e-6)) error stop 11
    if (any(abs(delta(3, mob_var) - 7.0) > 1e-6)) error stop 12

    ! Part 3: 1D vector-subscripted ArrayItem in where/elsewhere
    a = [1.0, -2.0, 3.0, -4.0, 5.0, -6.0, 7.0, -8.0, 9.0, 10.0]
    b = 0.0
    where (a(imm_var) > 0.0)
        b(mob_var) = a(imm_var) + 10.0
    elsewhere
        b(mob_var) = -1.0
    end where
    if (abs(b(1) - 15.0) > 1e-6) error stop 13
    if (abs(b(2) + 1.0) > 1e-6) error stop 14
    if (abs(b(3) - 17.0) > 1e-6) error stop 15
    if (abs(b(4) + 1.0) > 1e-6) error stop 16

    ! Part 4: 2D ArrayItem with scalar + vector subscript and non-1 lower bound
    idx0 = [5, 6, 7, 8]
    rho = 0.0
    rho(1, idx0) = [-1.0, 2.0, -3.0, 4.0]
    delta = 0.0
    where (rho(1, idx0) > 0.0)
        delta(2, mob_var) = rho(1, idx0) * 10.0
    elsewhere
        delta(2, mob_var) = -9.0
    end where
    if (abs(delta(2, 4) + 9.0) > 1e-6) error stop 17
    if (abs(delta(2, 3) - 20.0) > 1e-6) error stop 18
    if (abs(delta(2, 2) + 9.0) > 1e-6) error stop 19
    if (abs(delta(2, 1) - 40.0) > 1e-6) error stop 20

    ! Part 5: Non-unit stride triplet + vector subscript
    rho = 0.0
    rho(1, imm) = [1.0, -1.0, 2.0, -2.0]
    rho(3, imm) = [-3.0, 3.0, -4.0, 4.0]
    delta = -1.0
    where (rho(1:3:2, imm) > 0.0)
        delta(1:3:2, mob) = rho(1:3:2, imm) + 100.0
    elsewhere
        delta(1:3:2, mob) = 0.0
    end where
    if (any(abs(delta(1, mob) - [101.0, 0.0, 102.0, 0.0]) > 1e-6)) error stop 21
    if (any(abs(delta(2, mob) + 1.0) > 1e-6)) error stop 22
    if (any(abs(delta(3, mob) - [0.0, 103.0, 0.0, 104.0]) > 1e-6)) error stop 23

    ! Part 6: Overlapping vector subscripts where mask array is mutated in body
    idx1 = [1, 2, 3]
    idx2 = [2, 3, 4]
    a(1:4) = [1.0, 2.0, 3.0, 4.0]
    b(1:4) = 0.0
    where (a(idx1) > 0.0)
        a(idx2) = -1.0
    elsewhere
        b(idx1) = 99.0
    end where
    if (any(abs(a(1:4) - [1.0, -1.0, -1.0, -1.0]) > 1e-6)) error stop 24
    if (any(abs(b(1:4)) > 1e-6)) error stop 25

    print *, "ok"
end program
