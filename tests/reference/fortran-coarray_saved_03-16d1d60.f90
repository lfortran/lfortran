module coarray_saved_03_a
implicit none
logical(4), save :: __lfortran_global_init_coarray_saved_03_a_done = .false.
integer(4), pointer, save :: c

contains

subroutine __lfortran_global_init_coarray_saved_03_a()
    if (.not. __lfortran_global_init_coarray_saved_03_a_done) then
        __lfortran_global_init_coarray_saved_03_a_done = .true.
        call __module_4_prif_prif_init()
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(),&
         __module_18_coarray_saved_03_a_c__coarray_handle, __module_18_coarray_saved_03_a_c__coarray_data)
        call c_f_pointer(__module_18_coarray_saved_03_a_c__coarray_data, c)
    end if
end subroutine __lfortran_global_init_coarray_saved_03_a

end module coarray_saved_03_a

module coarray_saved_03_b
use coarray_saved_03_a, only: c
implicit none
logical(4), save :: __lfortran_global_init_coarray_free_coarray_saved_03_b_done = .false.
logical(4), save :: __lfortran_global_init_coarray_saved_03_b_done = .false.
integer(4), dimension(300), save :: b

contains

subroutine __lfortran_global_init_coarray_free_coarray_saved_03_b()
    if (.not. __lfortran_global_init_coarray_free_coarray_saved_03_b_done) then
        __lfortran_global_init_coarray_free_coarray_saved_03_b_done = .true.
        b = 1
    end if
end subroutine __lfortran_global_init_coarray_free_coarray_saved_03_b

subroutine __lfortran_global_init_coarray_saved_03_b()
    if (.not. __lfortran_global_init_coarray_saved_03_b_done) then
        __lfortran_global_init_coarray_saved_03_b_done = .true.
        call __module_4_prif_prif_init()
        call __lfortran_global_init_coarray_free_coarray_saved_03_b()
    end if
end subroutine __lfortran_global_init_coarray_saved_03_b

end module coarray_saved_03_b

module coarray_saved_03_c
use coarray_saved_03_b, only: b
use coarray_saved_03_a, only: c
implicit none
logical(4), save :: __lfortran_global_init_coarray_free_coarray_saved_03_c_done = .false.
logical(4), save :: __lfortran_global_init_coarray_saved_03_c_done = .false.
integer(4), dimension(300), save :: d

contains

subroutine __lfortran_global_init_coarray_free_coarray_saved_03_c()
    if (.not. __lfortran_global_init_coarray_free_coarray_saved_03_c_done) then
        __lfortran_global_init_coarray_free_coarray_saved_03_c_done = .true.
        d = 2
    end if
end subroutine __lfortran_global_init_coarray_free_coarray_saved_03_c

subroutine __lfortran_global_init_coarray_saved_03_c()
    if (.not. __lfortran_global_init_coarray_saved_03_c_done) then
        __lfortran_global_init_coarray_saved_03_c_done = .true.
        call __module_4_prif_prif_init()
        call __lfortran_global_init_coarray_free_coarray_saved_03_c()
    end if
end subroutine __lfortran_global_init_coarray_saved_03_c

end module coarray_saved_03_c

module coarray_saved_03_other
implicit none
logical(4), save :: __lfortran_global_init_coarray_free_coarray_saved_03_other_done = .false.
logical(4), save :: __lfortran_global_init_coarray_saved_03_other_done = .false.
integer(4), dimension(300), save :: o

contains

subroutine __lfortran_global_init_coarray_free_coarray_saved_03_other()
    if (.not. __lfortran_global_init_coarray_free_coarray_saved_03_other_done) then
        __lfortran_global_init_coarray_free_coarray_saved_03_other_done = .true.
        o = 3
    end if
end subroutine __lfortran_global_init_coarray_free_coarray_saved_03_other

subroutine __lfortran_global_init_coarray_saved_03_other()
    if (.not. __lfortran_global_init_coarray_saved_03_other_done) then
        __lfortran_global_init_coarray_saved_03_other_done = .true.
        call __lfortran_global_init_coarray_free_coarray_saved_03_other()
    end if
end subroutine __lfortran_global_init_coarray_saved_03_other

end module coarray_saved_03_other

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

interface
    subroutine __module_4_prif_prif_allocate_coarray(lcobounds, ucobounds, size_in_bytes, final_proc, coarray_handle,&
         allocated_memory, stat, errmsg, errmsg_alloc)
        type(c_ptr), intent(out) :: allocated_memory
        type(prif_coarray_handle), intent(out) :: coarray_handle
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        procedure(prif_coarray_cleanup_interface), pointer, intent(in) :: final_proc
        integer(8), dimension(:), intent(in) :: lcobounds
        integer(8), intent(in) :: size_in_bytes
        integer(4), intent(out), optional :: stat
        integer(8), dimension(:), intent(in) :: ucobounds
    end subroutine __module_4_prif_prif_allocate_coarray
end interface

interface
    subroutine __module_4_prif_prif_init(stat)
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_init
end interface

interface
    subroutine prif_coarray_cleanup_interface(handle) bind(c)
        type(prif_coarray_handle), intent(in), value :: handle
    end subroutine prif_coarray_cleanup_interface
end interface

