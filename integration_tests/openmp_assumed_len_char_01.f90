program openmp_assumed_len_char_01
    implicit none
    character(len=5) :: buf

    call test_intent_in("xyz")
    call test_default_none_shared("hello  ")

    buf = "abcde"
    call test_intent_inout(buf)
    if (buf /= "ABCDE") error stop 10

    buf = "world"
    call test_firstprivate_and_private(buf)
    if (buf /= "world") error stop 7
    call test_nonconstant_len(4)
    call test_loop_bound("1234")
    call test_pointer_string_private()
    call test_allocatable_string_private()
    buf = "abcde"
    call test_nested_assumed_len(buf)
    if (buf /= "abcde") error stop 22
    print *, "ok"
contains
    subroutine test_intent_in(t)
        character(len=*), intent(in) :: t
        integer :: i, n(2)
        n = 0
        !$omp parallel do
        do i = 1, 2
            n(i) = len(t)
        end do
        !$omp end parallel do
        if (any(n /= 3)) error stop 1
    end subroutine test_intent_in

    subroutine test_default_none_shared(s)
        character(len=*), intent(in) :: s
        integer :: i, n
        n = 0
        !$omp parallel do default(none) private(i) shared(s) reduction(+:n)
        do i = 1, 4
            n = n + len_trim(s)
        end do
        !$omp end parallel do
        if (n /= 20) error stop 2
    end subroutine test_default_none_shared

    subroutine test_intent_inout(s)
        character(len=*), intent(inout) :: s
        integer :: i, k
        !$omp parallel do shared(s) private(i, k)
        do i = 1, len(s)
            k = iachar(s(i:i))
            if (k >= iachar('a') .and. k <= iachar('z')) then
                s(i:i) = achar(k - 32)
            end if
        end do
        !$omp end parallel do
    end subroutine test_intent_inout

    subroutine test_firstprivate_and_private(s)
        character(len=*), intent(inout) :: s
        integer :: i, lens(2)
        character(len=len(s)) :: tmp
        !$omp parallel firstprivate(s)
            if (len(s) /= 5) error stop 3
            if (s /= "world") error stop 4
            s = "ab"
            if (len(s) /= 5) error stop 5
            if (len_trim(s) /= 2) error stop 6
        !$omp end parallel

        tmp = "zzzzz"
        lens = 0
        !$omp parallel do private(tmp)
        do i = 1, 2
            tmp = "hi"
            lens(i) = len(tmp) + len_trim(tmp)
        end do
        !$omp end parallel do
        if (any(lens /= 7)) error stop 8
        if (tmp /= "zzzzz") error stop 9
    end subroutine test_firstprivate_and_private

    subroutine test_nonconstant_len(m)
        integer, intent(in) :: m
        character(len=m) :: s
        integer :: i, n(2)
        s = "abcd"
        n = 0
        !$omp parallel do shared(s)
        do i = 1, 2
            n(i) = len(s)
        end do
        !$omp end parallel do
        if (any(n /= 4)) error stop 11
    end subroutine test_nonconstant_len

    subroutine test_loop_bound(t)
        character(len=*), intent(in) :: t
        integer :: i, s
        s = 0
        !$omp parallel do reduction(+:s)
        do i = 1, len(t)
            s = s + i
        end do
        !$omp end parallel do
        if (s /= 10) error stop 12
    end subroutine test_loop_bound

    subroutine test_pointer_string_private()
        character(len=5), target :: tgt, tgt2
        character(len=:), pointer :: p
        integer :: i, lens(2)
        tgt = "hello"
        tgt2 = "world"
        p => tgt
        lens = 0
        !$omp parallel do private(p)
        do i = 1, 2
            p => tgt
            lens(i) = len(p)
        end do
        !$omp end parallel do
        if (any(lens /= 5)) error stop 13
        if (tgt /= "hello") error stop 14

        lens = 0
        !$omp parallel do firstprivate(p)
        do i = 1, 2
            if (p /= "hello") error stop 15
            p => tgt2
            lens(i) = len(p)
        end do
        !$omp end parallel do
        if (any(lens /= 5)) error stop 16
        if (tgt /= "hello") error stop 17
        if (tgt2 /= "world") error stop 18
        if (p /= "hello") error stop 19
    end subroutine test_pointer_string_private

    subroutine test_allocatable_string_private()
        character(len=:), allocatable :: s
        integer :: i, lens(2)
        lens = 0
        !$omp parallel do private(s)
        do i = 1, 2
            s = "hello"
            lens(i) = len(s)
        end do
        !$omp end parallel do
        if (any(lens /= 5)) error stop 20
        if (allocated(s)) error stop 21
    end subroutine test_allocatable_string_private

    subroutine test_nested_assumed_len(s)
        character(len=*), intent(inout) :: s
        !$omp parallel shared(s)
            !$omp parallel firstprivate(s)
                if (len(s) /= 5) error stop 23
                if (s /= "abcde") error stop 24
                s = "xy"
                if (len(s) /= 5) error stop 25
                if (len_trim(s) /= 2) error stop 26
            !$omp end parallel
            if (s /= "abcde") error stop 27
        !$omp end parallel
    end subroutine test_nested_assumed_len
end program openmp_assumed_len_char_01
