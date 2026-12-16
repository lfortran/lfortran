program equivalence_52
    use equivalence_52_mod
    implicit none
    integer :: i, j, k, idx

    ka = reshape([1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0], [2, 3])
    do i = 1, 6
        if (abs(absa(i) - dble(i)) > 1.0d-12) error stop 1
    end do

    absa(4) = 42.0d0
    if (abs(ka(2, 2) - 42.0d0) > 1.0d-12) error stop 2

    do k = 1, 2
        idx = 0
        do j = 13, 59
            do i = 1, 5
                idx = idx + 1
                kb(i, j, k) = dble(k * 1000 + idx)
            end do
        end do
    end do

    do k = 1, 2
        do idx = 1, 235
            if (abs(absb(idx, k) - dble(k * 1000 + idx)) > 1.0d-12) error stop 3
        end do
    end do

    idx = 0
    do j = 13, 15
        do i = 1, 5
            idx = idx + 1
            kc(i, j) = dble(idx)
        end do
    end do
    do i = 1, 10
        if (abs(absc(i) - dble(i + 5)) > 1.0d-12) error stop 4
    end do

    print *, "ok"
end program
