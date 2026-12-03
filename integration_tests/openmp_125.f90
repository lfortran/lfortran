module openmp_125_mod
    implicit none
    type :: range_t
        integer :: lo, hi, st
    end type
    type, extends(range_t) :: scaled_range_t
        integer :: k
    end type
    type :: buf_t
        integer :: n
        integer :: a(8)
    end type
contains
    integer function scale_of(x) result(r)
        class(range_t), intent(in) :: x
        select type (x)
        type is (scaled_range_t)
            r = x%k
        class default
            r = -1
        end select
    end function

    subroutine fill_type(self, b)
        type(range_t), intent(in) :: self
        integer, intent(inout) :: b(:)
        integer :: i
        !$omp parallel do
        do i = self%lo, self%hi, self%st
            b(i) = i + self%hi
        end do
        !$omp end parallel do
    end subroutine

    subroutine fill_class(self, b)
        class(range_t), intent(in) :: self
        integer, intent(inout) :: b(:)
        integer :: i
        !$omp parallel do
        do i = self%lo, self%hi, self%st
            b(i) = i * self%lo
        end do
        !$omp end parallel do
    end subroutine

    subroutine fill_dynamic(self, b)
        class(range_t), intent(in) :: self
        integer, intent(inout) :: b(:)
        integer :: i
        !$omp parallel do
        do i = self%lo, self%hi
            b(i) = i * scale_of(self)
        end do
        !$omp end parallel do
    end subroutine

    subroutine fill_dynamic_copy(self, b)
        class(range_t), intent(in) :: self
        integer, intent(inout) :: b(:)
        integer :: i
        !$omp parallel do firstprivate(self)
        do i = self%lo, self%hi
            b(i) = i + scale_of(self)
        end do
        !$omp end parallel do
    end subroutine

    ! A variable that no clause privatizes is shared: the region writes to
    ! the original, also when a loop bound uses one of its components
    subroutine fill_inout(s)
        type(buf_t), intent(inout) :: s
        integer :: i
        !$omp parallel do
        do i = 1, s%n
            s%a(i) = 10 * i
        end do
        !$omp end parallel do
    end subroutine

    subroutine fill_inout_class(s)
        class(buf_t), intent(inout) :: s
        integer :: i
        !$omp parallel do
        do i = 1, s%n
            s%a(i) = 20 * i
        end do
        !$omp end parallel do
    end subroutine

    subroutine read_inout_class(self, b)
        class(range_t), intent(inout) :: self
        integer, intent(inout) :: b(:)
        integer :: i
        !$omp parallel do
        do i = 1, 4
            b(i) = i * self%lo
        end do
        !$omp end parallel do
    end subroutine

    ! A region nested in a region that privatizes the variable uses the copy
    subroutine nested_copy_class(self, b, c)
        class(range_t), intent(in) :: self
        integer, intent(inout) :: b(:), c(:)
        integer :: i
        !$omp parallel firstprivate(self) num_threads(2)
        !$omp parallel do
        do i = self%lo, self%hi
            b(i) = i + scale_of(self)
        end do
        !$omp end parallel do
        !$omp parallel do
        do i = 1, 4
            c(i) = self%hi
        end do
        !$omp end parallel do
        !$omp end parallel
    end subroutine

    subroutine nested_copy_type(self, b, c)
        type(range_t), intent(in) :: self
        integer, intent(inout) :: b(:), c(:)
        integer :: i
        !$omp parallel firstprivate(self) num_threads(2)
        !$omp parallel do
        do i = self%lo, self%hi
            b(i) = i + self%hi
        end do
        !$omp end parallel do
        !$omp parallel do
        do i = 1, 4
            c(i) = self%lo
        end do
        !$omp end parallel do
        !$omp end parallel
    end subroutine
end module

program openmp_125
    use openmp_125_mod, only: range_t, scaled_range_t, buf_t, fill_type, fill_class, &
        fill_dynamic, fill_dynamic_copy, fill_inout, fill_inout_class, read_inout_class, &
        nested_copy_class, nested_copy_type
    implicit none
    type :: dd
        integer :: n
    end type
    type :: da
        integer, allocatable :: a(:)
    end type
    type :: dm
        integer :: m
        integer :: a(3, 4)
    end type
    type :: dv
        integer :: n
        integer, allocatable :: a(:)
    end type
    type(dd) :: s
    type(da) :: v
    type(dm) :: w
    type(dv) :: u
    type(buf_t) :: buf
    type(range_t) :: r
    type(scaled_range_t) :: sr
    integer :: b(8), c(4), i, j, total, nthreads

    s%n = 4
    b = 0
    !$omp parallel do
    do i = 1, s%n
        b(i) = i + s%n
    end do
    !$omp end parallel do
    if (any(b /= [5, 6, 7, 8, 0, 0, 0, 0])) error stop

    total = 0
    !$omp parallel do firstprivate(s) reduction(+:total)
    do i = 1, 8
        total = total + s%n
    end do
    !$omp end parallel do
    if (total /= 32) error stop

    total = 0
    nthreads = 0
    !$omp parallel private(s) reduction(+:total, nthreads)
    s%n = 1
    total = total + s%n
    nthreads = nthreads + 1
    !$omp end parallel
    if (nthreads < 1 .or. total /= nthreads) error stop
    ! Only the private copies were changed
    !$ if (s%n /= 4) error stop

    allocate(v%a(3))
    v%a = [1, 2, 3]
    total = 0
    !$omp parallel do firstprivate(v) reduction(+:total)
    do i = 1, 8
        v%a(1) = v%a(1) + 100
        total = total + v%a(2)
    end do
    !$omp end parallel do
    if (total /= 16) error stop
    ! Each private copy has its own allocatable component
    !$ if (any(v%a /= [1, 2, 3])) error stop

    ! A unit step: parallel do ignores the loop step (#17910)
    r = range_t(2, 5, 1)
    b = 0
    call fill_type(r, b)
    if (any(b /= [0, 7, 8, 9, 10, 0, 0, 0])) error stop

    b = 0
    call fill_class(r, b)
    if (any(b /= [0, 4, 6, 8, 10, 0, 0, 0])) error stop

    ! The region keeps the dynamic type of a polymorphic dummy
    sr%lo = 3
    sr%hi = 6
    sr%st = 1
    sr%k = 7
    b = 0
    call fill_dynamic(sr, b)
    if (any(b /= [0, 0, 21, 28, 35, 42, 0, 0])) error stop

    b = 0
    call fill_dynamic_copy(sr, b)
    if (any(b /= [0, 0, 10, 11, 12, 13, 0, 0])) error stop

    ! Writes to a shared variable whose component is a loop bound
    u%n = 8
    allocate(u%a(8))
    u%a = 0
    !$omp parallel do
    do i = 1, u%n
        u%a(i) = i
    end do
    !$omp end parallel do
    if (any(u%a /= [1, 2, 3, 4, 5, 6, 7, 8])) error stop

    u%a = 0
    !$omp parallel
    !$omp do
    do i = 1, u%n
        u%a(i) = 2 * i
    end do
    !$omp end do
    !$omp end parallel
    if (any(u%a /= [2, 4, 6, 8, 10, 12, 14, 16])) error stop

    w%m = 3
    w%a = 0
    !$omp parallel do private(j)
    do i = 1, 4
        do j = 1, w%m
            w%a(j, i) = 10 * i + j
        end do
    end do
    !$omp end parallel do
    if (sum(w%a) /= 324 .or. w%a(2, 3) /= 32) error stop

    buf%n = 6
    buf%a = 0
    call fill_inout(buf)
    if (any(buf%a /= [10, 20, 30, 40, 50, 60, 0, 0])) error stop
    call fill_inout_class(buf)
    if (any(buf%a /= [20, 40, 60, 80, 100, 120, 0, 0])) error stop

    r%lo = 2
    b = 0
    call read_inout_class(r, b)
    if (any(b /= [2, 4, 6, 8, 0, 0, 0, 0])) error stop

    ! Nested regions
    b = 0
    c = 0
    call nested_copy_class(sr, b, c)
    if (any(b /= [0, 0, 10, 11, 12, 13, 0, 0])) error stop
    if (any(c /= 6)) error stop
    r = range_t(2, 5, 1)
    b = 0
    c = 0
    call nested_copy_type(r, b, c)
    if (any(b /= [0, 7, 8, 9, 10, 0, 0, 0])) error stop
    if (any(c /= 2)) error stop
    print *, "ok"
end program
