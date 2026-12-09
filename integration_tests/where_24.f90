program where_24
    implicit none
    real(8) :: wp2(4), Skw(4), sigma_sqd_w(4), mixt_frac(4), out_arr(4)
    real(8) :: w_1_n(4), w_2_n(4), mixt_frac_max_mag
    real(8), target :: arr(5)
    real(8), pointer :: p1(:), p2(:)
    logical :: mask(4)

    ! Part 1: simple WHERE with sequential assignment + min(max(...))
    wp2 = [0.0d0, 1.0d0, 1.0d0, 1.0d0]
    mixt_frac = -999.0d0
    out_arr = -888.0d0
    where (wp2 > 0.5d0)
        mixt_frac = 0.5d0
        mixt_frac = min(max(mixt_frac, 0.01d0), 0.99d0)
        out_arr = mixt_frac
    elsewhere
        mixt_frac = 0.75d0
        out_arr = mixt_frac
    endwhere
    if (abs(mixt_frac(1) - 0.75d0) > 1.0d-12) error stop 1
    if (any(abs(mixt_frac(2:4) - 0.5d0) > 1.0d-12)) error stop 2
    if (any(abs(out_arr - mixt_frac) > 1.0d-12)) error stop 3

    ! Part 2: nested WHERE with sqrt/division on masked-out negative values
    wp2 = [4.0d-4, 4.0000005d-4, 4.0000005d-4, 4.0000005d-4]
    Skw = [-3.5d-5, -1.0d-4, 0.0d0, -5.0d-6]
    sigma_sqd_w = 0.12d0
    mixt_frac_max_mag = 1.0d0 - 1.0337033285273911d-2
    mixt_frac = -999.0d0

    where (wp2 > 4.0d-4)
        where (abs(Skw) <= 1.0d-5)
            mixt_frac = 0.5d0
        elsewhere
            mixt_frac = 0.5d0 * (1.0d0 - Skw / sqrt(4.0d0 * (1.0d0 - sigma_sqd_w)**3 + Skw**2))
        endwhere
        mixt_frac = min(max(mixt_frac, 1.0d0 - mixt_frac_max_mag), mixt_frac_max_mag)
        w_1_n = sqrt(((1.0d0 - mixt_frac) / mixt_frac) * (1.0d0 - sigma_sqd_w))
        w_2_n = -sqrt((mixt_frac / (1.0d0 - mixt_frac)) * (1.0d0 - sigma_sqd_w))
    elsewhere
        mixt_frac = 0.5d0
        w_1_n = sqrt(1.0d0 - sigma_sqd_w)
        w_2_n = -sqrt(1.0d0 - sigma_sqd_w)
    endwhere

    if (abs(mixt_frac(1) - 0.5d0) > 1.0d-12) error stop 4
    if (abs(mixt_frac(2) - 0.5d0 * (1.0d0 + 1.0d-4 / sqrt(4.0d0 * 0.88d0**3 + 1.0d-8))) > 1.0d-12) error stop 5
    if (abs(mixt_frac(3) - 0.5d0) > 1.0d-12) error stop 6
    if (abs(mixt_frac(4) - 0.5d0) > 1.0d-12) error stop 7
    if (any(w_1_n /= w_1_n)) error stop 8
    if (any(w_2_n /= w_2_n)) error stop 9
    if (abs(w_1_n(1) - sqrt(0.88d0)) > 1.0d-12) error stop 10
    if (abs(w_1_n(3) - sqrt(0.88d0)) > 1.0d-12) error stop 11
    if (abs(w_2_n(3) + sqrt(0.88d0)) > 1.0d-12) error stop 12

    ! Part 3: pointer aliasing inside WHERE must still preserve snapshot semantics
    arr = [10.0d0, 2.0d0, -3.0d0, 4.0d0, 5.0d0]
    p1 => arr(2:5)
    p2 => arr(1:4)
    mask = [.true., .true., .true., .true.]
    where (mask)
        p1 = max(p2, 0.0d0)
    endwhere
    if (abs(arr(1) - 10.0d0) > 1.0d-12) error stop 13
    if (abs(arr(2) - 10.0d0) > 1.0d-12) error stop 14
    if (abs(arr(3) - 2.0d0) > 1.0d-12) error stop 15
    if (abs(arr(4) - 0.0d0) > 1.0d-12) error stop 16
    if (abs(arr(5) - 4.0d0) > 1.0d-12) error stop 17

    print *, "ok"
end program
