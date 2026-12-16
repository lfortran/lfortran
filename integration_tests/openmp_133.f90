program openmp_133
    implicit none

    type :: box_t
        integer :: val
    end type

    integer, target :: a, b
    integer, pointer :: q, np
    type(box_t), target :: box1, box2
    type(box_t), pointer :: sp

    a = 1
    b = 4
    box1%val = 10
    box2%val = 20

    ! 1. private scalar pointer (initially disassociated)
    q => null()
    !$omp parallel private(q)
    q => b
    if (.not. associated(q)) error stop 1
    if (.not. associated(q, b)) error stop 2
    if (q /= 4) error stop 3
    !$omp end parallel
    if (associated(q)) error stop 4

    ! 2. private scalar pointer (initially associated, reassociated inside)
    q => a
    !$omp parallel private(q)
    q => b
    if (.not. associated(q, b)) error stop 5
    if (q /= 4) error stop 6
    !$omp end parallel
    if (.not. associated(q, a)) error stop 7
    if (q /= 1) error stop 8

    ! 3. firstprivate scalar pointer (initially associated, reassociated inside)
    q => b
    !$omp parallel firstprivate(q)
    if (.not. associated(q)) error stop 9
    if (.not. associated(q, b)) error stop 10
    if (q /= 4) error stop 11
    q => a
    if (.not. associated(q, a)) error stop 12
    if (q /= 1) error stop 13
    !$omp end parallel
    if (.not. associated(q, b)) error stop 14
    if (q /= 4) error stop 15

    ! 4. firstprivate disassociated scalar pointer
    np => null()
    !$omp parallel firstprivate(np)
    if (associated(np)) error stop 16
    !$omp end parallel

    ! 5. private and firstprivate derived-type scalar pointer
    sp => null()
    !$omp parallel private(sp)
    sp => box1
    if (.not. associated(sp)) error stop 17
    if (sp%val /= 10) error stop 18
    !$omp end parallel
    if (associated(sp)) error stop 19

    sp => box1
    !$omp parallel firstprivate(sp)
    if (.not. associated(sp)) error stop 20
    if (sp%val /= 10) error stop 21
    sp => box2
    if (sp%val /= 20) error stop 22
    !$omp end parallel
    if (.not. associated(sp)) error stop 23
    if (sp%val /= 10) error stop 24

    ! 6. firstprivate scalar pointer in a task
    q => b
    !$omp parallel
    !$omp single
    !$omp task firstprivate(q)
    if (.not. associated(q)) error stop 25
    if (q /= 4) error stop 26
    q => a
    if (q /= 1) error stop 27
    !$omp end task
    !$omp taskwait
    !$omp end single
    !$omp end parallel
    if (.not. associated(q, b)) error stop 28
    if (q /= 4) error stop 29

end program
