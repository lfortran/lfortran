! Atomic constructs nested in BLOCK, ASSOCIATE, DO WHILE and SELECT CASE inside
! a parallel loop
program openmp_atomic_04
    implicit none
    integer, parameter :: n = 50000, m = 2000
    integer :: i, k, v, w(3), in_block, in_associate, in_while, in_select
    integer :: largest, captured, last

    w = 1
    in_block = 0
    in_associate = 0
    in_while = 0
    in_select = 0

    !$omp parallel do num_threads(8) private(k)
    do i = 1, n
        block
            integer :: j
            j = 2
            !$omp atomic
            in_block = in_block + sum(w)*j
        end block
        associate (q => w(1:2))
            !$omp atomic
            in_associate = in_associate + sum(q)
        end associate
        k = 0
        do while (k < 2)
            k = k + 1
            !$omp atomic
            in_while = in_while + sum(w)
        end do
        select case (mod(i, 2))
        case (0)
            !$omp atomic
            in_select = in_select + sum(w)
        case default
            !$omp atomic
            in_select = in_select + 2*sum(w)
        end select
    end do
    !$omp end parallel do

    print *, in_block, in_associate, in_while, in_select
    if (in_block /= 6*n) error stop 1
    if (in_associate /= 2*n) error stop 2
    if (in_while /= 6*n) error stop 3
    if (in_select /= 9*n/2) error stop 4

    ! Constructs that need a lock
    largest = 0
    captured = 0
    last = 0
    !$omp parallel do num_threads(4) private(v)
    do i = 1, m
        select case (mod(i, 2))
        case (0)
            !$omp atomic
            largest = max(largest, i)
        end select
        block
            !$omp atomic capture
            captured = captured + 1
            v = captured
            !$omp end atomic
        end block
        if (v == m) last = v
    end do
    !$omp end parallel do

    print *, largest, captured, last
    if (largest /= m) error stop 5
    if (captured /= m) error stop 6
    if (last /= m) error stop 7
end program
