! An associate name is private to each execution of the construct in a parallel
! region, also if its selector is a module or saved variable
module openmp_152_m
    implicit none
    integer :: a(1000) = 1
    integer, save :: counter = 0
    !$omp threadprivate(counter)
contains
    integer function inside() result(r)
        integer :: i, k
        r = 0
        !$omp parallel do private(k) reduction(+:r) num_threads(4)
        do i = 1, 1000
            associate (w => a(i:i))
                do k = 1, 100
                    w(1) = w(1) + 1
                end do
                if (w(1) == 101) r = r + 1
            end associate
        end do
        !$omp end parallel do
    end function

    integer function around() result(r)
        integer :: i
        r = 0
        associate (w => a)
            !$omp parallel do reduction(+:r) num_threads(4)
            do i = 1, 1000
                w(i) = i
                r = r + w(i)
            end do
            !$omp end parallel do
        end associate
    end function

    ! The selector is the copy of the variable of each thread
    integer function threadprivate_selector() result(r)
        integer :: i
        r = 0
        !$omp parallel do reduction(+:r) num_threads(4)
        do i = 1, 1000
            associate (w => counter)
                w = i
                if (counter == i) r = r + 1
            end associate
        end do
        !$omp end parallel do
    end function
end module

program openmp_152
    use openmp_152_m
    implicit none
    integer :: r
    r = inside()
    if (r /= 1000) error stop
    if (any(a /= 101)) error stop
    r = around()
    if (r /= 500500) error stop
    if (sum(a) /= 500500) error stop
    r = threadprivate_selector()
    if (r /= 1000) error stop
end program
