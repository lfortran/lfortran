! A pointer associated with an assumed-shape TARGET dummy stays associated
! with the actual argument, a component of an array of derived type, after
! the procedure returns (F2018 15.5.2.4)
module struct_component_target_dummy_01_mod
    implicit none

    type :: cell_t
        real :: depth
        integer :: owner
        logical :: wet
        real(8) :: volume
    end type

    type :: base_t
        integer(1) :: kind_of = 1
        real(8) :: weight = 0
        integer :: number = 0
        type(cell_t) :: cells(3)
    end type

    type, extends(base_t) :: extended_t
        real(8) :: more = 9
        integer :: own = 0
    end type

    type :: watch_t
        real, pointer :: values(:) => null()
    end type

    integer, pointer :: owners(:) => null()
    logical, pointer :: wet(:) => null()
contains
    function watch(values) result(w)
        real, target, intent(inout) :: values(:)
        type(watch_t) :: w
        w%values => values
    end function

    subroutine keep_owners(list)
        integer, target :: list(:)
        owners => list
        list = list + 1
    end subroutine

    subroutine keep_wet(map)
        logical, target, intent(in) :: map(:)
        wet => map
    end subroutine

    ! Not associated with the actual argument: a contiguous dummy
    real(8) function total(volumes)
        real(8), target, contiguous, intent(in) :: volumes(:)
        real(8), pointer :: v(:)
        v => volumes
        total = sum(v)
    end function

    ! For components that are inherited from a parent type
    real(8) function weigh(weights)
        real(8), target, intent(in) :: weights(:)
        weigh = sum(weights)
    end function

    subroutine renumber(numbers)
        integer, target, intent(inout) :: numbers(:)
        numbers = 10*numbers
    end subroutine
end module

program struct_component_target_dummy_01
    use struct_component_target_dummy_01_mod
    implicit none
    type(cell_t), pointer :: river(:)
    type(cell_t), allocatable, target :: lake(:, :)
    type(cell_t), target :: pond(0:4)
    type(extended_t), target :: parcels(3)
    type(watch_t) :: w, list(2)
    integer :: i

    allocate(river(3), lake(2, 3))
    river%depth = [1.0, 2.0, 3.0]
    w = watch(river(:)%depth)
    river(2)%depth = 20.0
    if (size(w%values) /= 3 .or. lbound(w%values, 1) /= 1) error stop 1
    if (any(w%values /= [1.0, 20.0, 3.0])) error stop 2
    w%values(3) = 30.0
    if (river(3)%depth /= 30.0) error stop 3

    list = [watch(river%depth), watch(river(2:)%depth)]
    river%depth = [4.0, 5.0, 6.0]
    if (any(list(1)%values /= [4.0, 5.0, 6.0])) error stop 4
    if (any(list(2)%values /= [5.0, 6.0])) error stop 5

    pond%owner = [(i, i = 0, 4)]
    call keep_owners(pond%owner)
    if (any(pond%owner /= [1, 2, 3, 4, 5])) error stop 6
    pond%owner = pond%owner * 10
    if (any(owners /= [10, 20, 30, 40, 50])) error stop 7
    call keep_owners(pond(4:0:-2)%owner)
    if (any(pond%owner /= [11, 20, 31, 40, 51])) error stop 8
    pond(2)%owner = 7
    if (any(owners /= [51, 7, 11])) error stop 9

    lake%wet = .false.
    call keep_wet(lake(2, :)%wet)
    lake(2, 1)%wet = .true.
    lake(1, 2)%wet = .true.
    if (size(wet) /= 3) error stop 10
    if (any(wet .neqv. [.true., .false., .false.])) error stop 11

    pond%volume = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0]
    if (abs(total(pond%volume) - 15.0d0) > 1.0d-12) error stop 12
    if (abs(total(pond(1::2)%volume) - 6.0d0) > 1.0d-12) error stop 13
    deallocate(river)

    parcels%weight = [1.0d0, 2.0d0, 3.0d0]
    if (abs(weigh(parcels%weight) - 6.0d0) > 1.0d-12) error stop 14
    if (abs(weigh(parcels(3:1:-2)%weight) - 4.0d0) > 1.0d-12) error stop 15
    parcels%number = [1, 2, 3]
    parcels%own = [4, 5, 6]
    call renumber(parcels%number)
    call renumber(parcels(2:)%own)
    if (any(parcels%number /= [10, 20, 30])) error stop 16
    if (any(parcels%own /= [4, 50, 60])) error stop 17
    if (any(parcels%weight /= [1.0d0, 2.0d0, 3.0d0])) error stop 18
    parcels(2)%cells%volume = [7.0d0, 8.0d0, 9.0d0]
    if (abs(weigh(parcels(2)%cells%volume) - 24.0d0) > 1.0d-12) error stop 19
    if (abs(weigh(parcels(2)%cells(2:)%volume) - 17.0d0) > 1.0d-12) error stop 20
    print *, "ok"
end program
