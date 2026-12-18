! Allocatable coarray components: allocated and deallocated in type-bound
! procedures, and coindexed (sections, elements) through the object.
module coarrays_93_m
    implicit none
    type :: ex_t
        real, pointer :: data_3d(:,:,:) => null()
        real, allocatable :: halo(:,:,:)[:]
        integer, allocatable :: count[:]
        integer, allocatable :: caf[:]
    contains
        procedure :: init, send, finish
    end type
contains
    subroutine init(this, n)
        class(ex_t), intent(inout) :: this
        integer, intent(in) :: n
        allocate(this%data_3d(n, 2, n))
        allocate(this%halo(n, 2, 1)[*])
        allocate(this%count[*])
        this%data_3d = this_image()
        this%halo = 0
        this%count = 0
    end subroutine

    subroutine send(this, nb)
        class(ex_t), intent(inout) :: this
        integer, intent(in) :: nb
        this%halo(1:size(this%data_3d, 1), :, 1:1)[nb] = this%data_3d(:, :, 2:2)
        this%count[nb] = this_image()
    end subroutine

    subroutine finish(this)
        class(ex_t), intent(inout) :: this
        deallocate(this%halo, this%count)
    end subroutine
end module

program coarrays_93
    use coarrays_93_m
    implicit none
    type(ex_t) :: x
    integer :: me, n, src, nb

    me = this_image()
    n = num_images()
    src = merge(1, me + 1, me == n)
    nb = merge(n, me - 1, me == 1)
    if (allocated(x%halo)) error stop 1
    call x%init(4)
    if (.not. allocated(x%halo) .or. .not. allocated(x%count)) error stop 2
    sync all
    call x%send(src)
    sync all
    if (any(x%halo /= nb)) error stop 3
    if (x%count /= nb) error stop 4
    if (any(x%halo(:, 2, 1)[src] /= me)) error stop 5
    if (x%count[src] /= me) error stop 6
    sync all
    call x%finish()
    if (allocated(x%halo) .or. allocated(x%count)) error stop 7
    allocate(x%caf[3:*])
    if (any(lcobound(x%caf) /= [3])) error stop 8
    if (ucobound(x%caf, 1) /= n + 2) error stop 9
    if (me == 1) print *, "ok"
end program
