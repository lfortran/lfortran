#define STRIP(x) UNWRAP x
#define UNWRAP(content) content
#define SIMD_CLAUSE(clauses) !$OMP SIMD STRIP(clauses)
#define SIMD_LOWER(clauses) !$omp simd STRIP(clauses)
#define OMP_PREFIX !$OMP
#define SIMD_NESTED(clauses) OMP_PREFIX SIMD STRIP(clauses)
#define SIMD_OBJ !$OMP SIMD STRIP((PRIVATE(k)))
#define PRIV_K PRIVATE(k)
#define OMP_COND(stmt) !$ stmt
#define VAL_INC 10
#define BAD_MACRO error stop 99
#define SIMD_WITH_COMMENT(clauses) !$OMP SIMD STRIP(clauses) ! BAD_MACRO

program cpp_pre_187
    implicit none
    integer :: i, j, k, cond_val
    real(8) :: a(8), s

    ! 1. Exact issue #22378 pattern: uppercase !$OMP with STRIP/UNWRAP
    a = 0.0d0
    SIMD_CLAUSE((PRIVATE(k)))
    do i = 1, 8
        k = i
        a(i) = dble(k)
    end do
    if (abs(sum(a) - 36.0d0) > 1.0d-12) error stop 1

    ! 2. Multiple clauses and comma-separated variable list inside clause
    s = 0.0d0
    SIMD_CLAUSE((PRIVATE(j, k) REDUCTION(+:s)))
    do i = 1, 8
        j = i
        k = 2 * j
        s = s + dble(k)
    end do
    if (abs(s - 72.0d0) > 1.0d-12) error stop 2

    ! 3. Lowercase !$omp macro expansion with nested macro
    a = 0.0d0
    SIMD_LOWER((PRIV_K))
    do i = 1, 8
        k = i + 1
        a(i) = dble(k)
    end do
    if (abs(sum(a) - 44.0d0) > 1.0d-12) error stop 3

    ! 4. Multi-level macro: object-like OMP_PREFIX + STRIP + UNWRAP + PRIV_K
    a = 0.0d0
    SIMD_NESTED((PRIV_K))
    do i = 1, 8
        k = i + 2
        a(i) = dble(k)
    end do
    if (abs(sum(a) - 52.0d0) > 1.0d-12) error stop 4

    ! 5. Object-like macro expanding to !$OMP + nested macro
    a = 0.0d0
    SIMD_OBJ
    do i = 1, 8
        k = i + 3
        a(i) = dble(k)
    end do
    if (abs(sum(a) - 60.0d0) > 1.0d-12) error stop 5

    ! 6. Direct !$OMP line with nested macro
    a = 0.0d0
    !$OMP SIMD STRIP((PRIVATE(k)))
    do i = 1, 8
        k = i + 4
        a(i) = dble(k)
    end do
    if (abs(sum(a) - 68.0d0) > 1.0d-12) error stop 6

    ! 7. OpenMP conditional compilation sentinel !$ in macro expansion
    cond_val = 0
    OMP_COND(cond_val = VAL_INC)
    if (cond_val /= 10) error stop 7

    ! 8. !$OMP macro with trailing inline comment and plain comment line
    ! BAD_MACRO
    a = 0.0d0
    SIMD_WITH_COMMENT((PRIVATE(k)))
    do i = 1, 8
        k = i
        a(i) = dble(k)
    end do
    if (abs(sum(a) - 36.0d0) > 1.0d-12) error stop 8

    print *, "ok"
end program cpp_pre_187
