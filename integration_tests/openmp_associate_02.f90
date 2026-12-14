module openmp_associate_02_mod
    implicit none

    type :: entry_t
        integer :: val = 0
        logical :: visible = .false.
    end type

    type :: batch_item_t
        integer, allocatable :: data(:)
        integer :: result = 0
    end type

contains

    subroutine process_item(val, visible, arr, res)
        integer, intent(in) :: val
        logical, intent(in) :: visible
        integer, intent(in) :: arr(:)
        integer, intent(out) :: res
        if (visible) then
            res = val + sum(arr)
        else
            res = -val
        end if
    end subroutine

    subroutine run_parallel_associate(entries, batch, n, threads)
        type(entry_t), intent(in) :: entries(:)
        type(batch_item_t), intent(inout) :: batch(:)
        integer, intent(in) :: n, threads
        integer :: i

        !$omp parallel do default(none) shared(entries, batch, n) &
        !$omp if(threads > 1 .and. n >= 16) num_threads(threads) schedule(dynamic, 4)
        do i = 1, n
            if (.not. allocated(batch(i)%data)) cycle
            associate(entry => entries(i), record => batch(i))
                call process_item(entry%val, entry%visible, record%data, record%result)
            end associate
        end do
        !$omp end parallel do
    end subroutine

end module

program openmp_associate_02
    use openmp_associate_02_mod
    implicit none

    type :: local_t
        integer :: x = 0
        integer :: y = 0
    end type

    integer, parameter :: nmax = 16
    type(entry_t) :: entries(nmax)
    type(batch_item_t) :: batch(nmax)
    type(local_t) :: items(nmax)
    integer :: out(nmax)
    integer :: i, n, threads

    n = nmax
    threads = 2

    ! 1. ASSOCIATE with module derived types and allocatable components inside !$omp parallel do
    do i = 1, n
        entries(i)%val = i * 2
        entries(i)%visible = (mod(i, 2) == 0)
        if (i /= 5) then
            allocate(batch(i)%data(2))
            batch(i)%data = [i, i + 1]
        end if
        batch(i)%result = -999
    end do

    call run_parallel_associate(entries, batch, n, threads)

    do i = 1, n
        if (i == 5) then
            if (batch(i)%result /= -999) error stop 1
        else if (mod(i, 2) == 0) then
            if (batch(i)%result /= i * 2 + (2 * i + 1)) error stop 2
        else
            if (batch(i)%result /= -i * 2) error stop 3
        end if
    end do

    ! 2. Local derived type + nested ASSOCIATE inside !$omp parallel do
    do i = 1, n
        items(i)%x = i
        items(i)%y = i * 10
        out(i) = 0
    end do

    !$omp parallel do default(none) shared(items, out, n) num_threads(2)
    do i = 1, n
        associate(it => items(i))
            associate(s => it%x + it%y)
                out(i) = s * 2
            end associate
        end associate
    end do
    !$omp end parallel do

    do i = 1, n
        if (out(i) /= (i + i * 10) * 2) error stop 4
    end do

    print *, "ok"
end program
