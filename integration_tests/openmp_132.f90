program openmp_132
    implicit none

    type :: box_t
        integer :: val
    end type

    integer, target :: b
    integer, pointer :: q
    integer, pointer :: np
    type(box_t), target :: box
    type(box_t), pointer :: sp

    ! Implicitly shared scalar pointer
    b = 4
    q => b
    !$omp parallel
    if (.not. associated(q)) error stop 1
    if (.not. associated(q, b)) error stop 2
    if (q /= 4) error stop 3
    !$omp end parallel

    ! Explicitly shared scalar pointer, reading and writing target
    !$omp parallel shared(q)
    if (q /= 4) error stop 4
    !$omp barrier
    !$omp single
    q = 9
    !$omp end single
    !$omp barrier
    if (q /= 9) error stop 5
    !$omp end parallel
    if (b /= 9) error stop 6

    ! Disassociated shared scalar pointer
    np => null()
    !$omp parallel shared(np)
    if (associated(np)) error stop 7
    !$omp end parallel

    ! Shared derived-type scalar pointer
    box%val = 12
    sp => box
    !$omp parallel shared(sp)
    if (.not. associated(sp)) error stop 8
    if (sp%val /= 12) error stop 9
    !$omp barrier
    !$omp single
    sp%val = 25
    !$omp end single
    !$omp barrier
    if (sp%val /= 25) error stop 10
    !$omp end parallel
    if (box%val /= 25) error stop 11

    ! Shared scalar pointer in a subroutine and nested task
    call check_sub(q)
    if (b /= 42) error stop 12

contains

    subroutine check_sub(p)
        integer, pointer, intent(inout) :: p
        !$omp parallel shared(p)
        if (.not. associated(p)) error stop 13
        if (p /= 9) error stop 14
        !$omp barrier
        !$omp single
        !$omp task shared(p)
        p = 42
        !$omp end task
        !$omp taskwait
        !$omp end single
        !$omp barrier
        if (p /= 42) error stop 15
        !$omp end parallel
    end subroutine

end program
