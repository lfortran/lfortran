program openmp_assumed_len_char_02
    implicit none
    character(len=2) :: nulls(2)
    character(len=3) :: words(3)
    character(len=2) :: mat(2, 2)
    character(:), allocatable :: alloc_arr(:)

    nulls = ['NA', 'na']
    words = ['foo', 'bar', 'baz']
    mat = reshape(['aa', 'bb', 'cc', 'dd'], [2, 2])

    call test_assumed_shape_shared(nulls)
    call test_assumed_shape_shared(words(2:3))
    call test_expr_len_shared(words, 3)
    call test_explicit_shape_shared(nulls)
    call test_local_auto_len(3)
    call test_firstprivate_and_private(nulls)
    call test_2d_assumed_shape(mat)

    allocate(character(len=4) :: alloc_arr(2))
    alloc_arr = ['abcd', 'efgh']
    call test_allocatable_firstprivate(alloc_arr)

    print *, "ok"
contains

    subroutine check_callee(vals, expected_len, expected_first, ok)
        character(*), intent(in) :: vals(:)
        integer, intent(in) :: expected_len
        character(*), intent(in) :: expected_first
        logical, intent(out) :: ok
        ok = (len(vals) == expected_len) .and. (size(vals) >= 1) .and. (vals(1) == expected_first)
    end subroutine

    subroutine test_assumed_shape_shared(arr)
        character(*), intent(in) :: arr(:)
        integer :: k, n
        logical :: ok
        integer :: expected_len
        character(len=len(arr)) :: expected_first

        n = 4
        expected_len = len(arr)
        expected_first = arr(1)
        ok = .true.
        !$omp parallel do reduction(.and.: ok)
        do k = 1, n
            block
                logical :: local_ok
                call check_callee(arr, expected_len, expected_first, local_ok)
                ok = ok .and. local_ok .and. (len(arr) == expected_len) .and. (arr(1) == expected_first)
            end block
        end do
        !$omp end parallel do
        if (.not. ok) error stop 1
    end subroutine

    subroutine test_expr_len_shared(arr, m)
        integer, intent(in) :: m
        character(len=m), intent(in) :: arr(:)
        integer :: k, n
        logical :: ok

        n = 4
        ok = .true.
        !$omp parallel do reduction(.and.: ok)
        do k = 1, n
            ok = ok .and. (len(arr) == m) .and. (size(arr) == 3) .and. (arr(2) == 'bar')
        end do
        !$omp end parallel do
        if (.not. ok) error stop 2
    end subroutine

    subroutine test_explicit_shape_shared(arr)
        character(*), intent(in) :: arr(2)
        integer :: k, n
        logical :: ok

        n = 4
        ok = .true.
        !$omp parallel do reduction(.and.: ok)
        do k = 1, n
            ok = ok .and. (len(arr) == 2) .and. (arr(1) == 'NA') .and. (arr(2) == 'na')
        end do
        !$omp end parallel do
        if (.not. ok) error stop 3
    end subroutine

    subroutine test_local_auto_len(m)
        integer, intent(in) :: m
        character(len=m) :: local_arr(2)
        integer :: k, n
        logical :: ok

        local_arr(1) = 'xyz'
        local_arr(2) = '123'
        n = 4
        ok = .true.
        !$omp parallel do reduction(.and.: ok)
        do k = 1, n
            ok = ok .and. (len(local_arr) == m) .and. (local_arr(1) == 'xyz') .and. (local_arr(2) == '123')
        end do
        !$omp end parallel do
        if (.not. ok) error stop 4
    end subroutine

    subroutine test_firstprivate_and_private(arr)
        character(*), intent(in) :: arr(:)
        character(len=len(arr)) :: copy(size(arr))
        logical :: ok

        copy = arr
        ok = .true.
        !$omp parallel firstprivate(copy) reduction(.and.: ok)
        ok = ok .and. (len(copy) == 2) .and. (copy(1) == 'NA') .and. (copy(2) == 'na')
        copy(1) = 'ZZ'
        ok = ok .and. (copy(1) == 'ZZ')
        !$omp end parallel
        if (.not. ok) error stop 5
        if (copy(1) /= 'NA') error stop 6

        ok = .true.
        !$omp parallel private(copy) reduction(.and.: ok)
        copy = 'OK'
        ok = ok .and. (len(copy) == 2) .and. (copy(1) == 'OK') .and. (copy(2) == 'OK')
        !$omp end parallel
        if (.not. ok) error stop 7
        if (copy(1) /= 'NA') error stop 8
    end subroutine

    subroutine test_2d_assumed_shape(mat)
        character(*), intent(in) :: mat(:, :)
        integer :: k, n
        logical :: ok

        n = 4
        ok = .true.
        !$omp parallel do reduction(.and.: ok)
        do k = 1, n
            ok = ok .and. (len(mat) == 2) .and. (mat(1, 1) == 'aa') .and. (mat(2, 2) == 'dd')
        end do
        !$omp end parallel do
        if (.not. ok) error stop 9
    end subroutine

    subroutine test_allocatable_firstprivate(arr)
        character(:), allocatable, intent(in) :: arr(:)
        character(:), allocatable :: copy(:)
        logical :: ok

        allocate(character(len=len(arr)) :: copy(size(arr)))
        copy = arr
        ok = .true.
        !$omp parallel firstprivate(copy) reduction(.and.: ok)
        ok = ok .and. (len(copy) == 4) .and. (size(copy) == 2) .and. (copy(1) == 'abcd') .and. (copy(2) == 'efgh')
        copy(1) = 'WXYZ'
        ok = ok .and. (copy(1) == 'WXYZ')
        !$omp end parallel
        if (.not. ok) error stop 10
        if (copy(1) /= 'abcd') error stop 11
    end subroutine

end program
