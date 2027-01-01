type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_allocate_01
implicit none
integer(4), pointer :: a
integer(4), dimension(:), pointer, save :: b
integer(4), dimension(:), pointer :: c
integer(4), dimension(:), pointer :: d
integer(4), pointer :: e
character(len=100, kind=1) :: errmsg
integer(4), pointer :: g
integer(4), pointer :: n
integer(4), pointer :: o
integer(4), dimension(:), pointer :: p
integer(4), dimension(:), pointer :: q
integer(4), dimension(10) :: ref
integer(4) :: s
integer(4) :: stat
integer(4), pointer :: x
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
if (associated(a)) then
    stat = 1
    errmsg = "Attempt to allocate an already allocated allocatable variable"
else
    call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8, null(), __cac_a__coarray_handle,&
         __cac_a__coarray_data, stat, errmsg)
    if (stat == 0) then
        call c_f_pointer(__cac_a__coarray_data, a)
    end if
end if
if (stat == 0) then
    if (associated(b)) then
        stat = 1
        errmsg = "Attempt to allocate an already allocated allocatable variable"
    else
        call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8*int(10, kind=8), null(),&
         __cac_b__coarray_handle, __cac_b__coarray_data, stat, errmsg)
        if (stat == 0) then
            call c_f_pointer(__cac_b__coarray_data, b, [10], [1])
        end if
    end if
end if
if (stat == 0) then
    if (associated(x)) then
        stat = 1
        errmsg = "Attempt to allocate an already allocated allocatable variable"
    else
        call __module_4_prif_prif_allocate_coarray([int(1, kind=8), int(1, kind=8)], [int(2, kind=8)], 4_8, null(),&
         __cac_x__coarray_handle, __cac_x__coarray_data, stat, errmsg)
        if (stat == 0) then
            call c_f_pointer(__cac_x__coarray_data, x)
        end if
    end if
end if
a = lcompilers_prif_this_image()
x = lcompilers_prif_this_image()
if (associated(a)) then
    call __module_4_prif_prif_deallocate_coarray(__cac_a__coarray_handle, stat, errmsg)
    if (stat == 0) then
        nullify (a)
    end if
else
    stat = 1
    errmsg = "Attempt to deallocate an unallocated allocatable variable"
end if
if (stat == 0) then
    if (associated(b)) then
        call __module_4_prif_prif_deallocate_coarray(__cac_b__coarray_handle, stat, errmsg)
        if (stat == 0) then
            nullify (b)
        end if
    else
        stat = 1
        errmsg = "Attempt to deallocate an unallocated allocatable variable"
    end if
end if
if (stat == 0) then
    if (associated(x)) then
        call __module_4_prif_prif_deallocate_coarray(__cac_x__coarray_handle, stat, errmsg)
        if (stat == 0) then
            nullify (x)
        end if
    else
        stat = 1
        errmsg = "Attempt to deallocate an unallocated allocatable variable"
    end if
end if
ref = 7
if (associated(c)) then
    stat = 1
    errmsg = "Attempt to allocate an already allocated allocatable variable"
else
    call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8*int(10, kind=8), null(),&
         __cac_c__coarray_handle, __cac_c__coarray_data, stat, errmsg)
    if (stat == 0) then
        call c_f_pointer(__cac_c__coarray_data, c, [size(ref, 1)], [1])
    end if
    if (stat == 0) then
        c = ref
    end if
end if
if (stat == 0) then
    call __module_4_prif_prif_sync_all(stat, errmsg)
else
    call __module_4_prif_prif_sync_all()
end if
if (associated(d)) then
    call __module_4_prif_prif_error_stop(.false.,&
         stop_code_char="Attempt to allocate an already allocated allocatable variable")
else
    call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8*int(10, kind=8), null(),&
         __cac_d__coarray_handle, __cac_d__coarray_data)
    call c_f_pointer(__cac_d__coarray_data, d, [size(ref, 1)], [1])
    d = ref
end if
call __module_4_prif_prif_sync_all()
if (associated(c)) then
    call __module_4_prif_prif_deallocate_coarray(__cac_c__coarray_handle, stat, errmsg)
    if (stat == 0) then
        nullify (c)
    end if
else
    stat = 1
    errmsg = "Attempt to deallocate an unallocated allocatable variable"
end if
if (stat == 0) then
    if (associated(d)) then
        call __module_4_prif_prif_deallocate_coarray(__cac_d__coarray_handle, stat, errmsg)
        if (stat == 0) then
            nullify (d)
        end if
    else
        stat = 1
        errmsg = "Attempt to deallocate an unallocated allocatable variable"
    end if
end if
if (associated(e)) then
    stat = 1
    errmsg = "Attempt to allocate an already allocated allocatable variable"
else
    call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8, null(), __cac_e__coarray_handle,&
         __cac_e__coarray_data, stat, errmsg)
    if (stat == 0) then
        call c_f_pointer(__cac_e__coarray_data, e)
    end if
    if (stat == 0) then
        e = 3
    end if
end if
if (stat == 0) then
    call __module_4_prif_prif_sync_all(stat, errmsg)
else
    call __module_4_prif_prif_sync_all()
end if
if (associated(g)) then
    call __module_4_prif_prif_error_stop(.false.,&
         stop_code_char="Attempt to allocate an already allocated allocatable variable")
else
    call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8, null(), __cac_g__coarray_handle,&
         __cac_g__coarray_data)
    call c_f_pointer(__cac_g__coarray_data, g)
    g = 4
end if
call __module_4_prif_prif_sync_all()
if (associated(e)) then
    call __module_4_prif_prif_deallocate_coarray(__cac_e__coarray_handle, stat, errmsg)
    if (stat == 0) then
        nullify (e)
    end if
else
    stat = 1
    errmsg = "Attempt to deallocate an unallocated allocatable variable"
end if
if (stat == 0) then
    if (associated(g)) then
        call __module_4_prif_prif_deallocate_coarray(__cac_g__coarray_handle, stat, errmsg)
        if (stat == 0) then
            nullify (g)
        end if
    else
        stat = 1
        errmsg = "Attempt to deallocate an unallocated allocatable variable"
    end if
end if
if (associated(n)) then
    s = 1
else
    call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8, null(), __cac_n__coarray_handle,&
         __cac_n__coarray_data, s)
    if (s == 0) then
        call c_f_pointer(__cac_n__coarray_data, n)
    end if
    if (s == 0) then
        n = 42
    end if
end if
if (s == 0) then
    if (associated(p)) then
        s = 1
    else
        call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8*int(10, kind=8), null(),&
         __cac_p__coarray_handle, __cac_p__coarray_data, s)
        if (s == 0) then
            call c_f_pointer(__cac_p__coarray_data, p, [10], [1])
        end if
        if (s == 0) then
            p = 42
        end if
    end if
end if
if (s == 0) then
    if (associated(o)) then
        s = 1
    else
        call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8, null(),&
         __cac_o__coarray_handle, __cac_o__coarray_data, s)
        if (s == 0) then
            call c_f_pointer(__cac_o__coarray_data, o)
        end if
        if (s == 0) then
            o = 42
        end if
    end if
end if
if (s == 0) then
    if (associated(q)) then
        s = 1
    else
        call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8*int(10, kind=8), null(),&
         __cac_q__coarray_handle, __cac_q__coarray_data, s)
        if (s == 0) then
            call c_f_pointer(__cac_q__coarray_data, q, [10], [1])
        end if
        if (s == 0) then
            q = 42
        end if
    end if
end if
if (s == 0) then
    call __module_4_prif_prif_sync_all(s)
else
    call __module_4_prif_prif_sync_all()
end if
if (associated(n)) then
    call __module_4_prif_prif_deallocate_coarray(__cac_n__coarray_handle, s)
    if (s == 0) then
        nullify (n)
    end if
else
    s = 1
end if
if (s == 0) then
    if (associated(p)) then
        call __module_4_prif_prif_deallocate_coarray(__cac_p__coarray_handle, s)
        if (s == 0) then
            nullify (p)
        end if
    else
        s = 1
    end if
end if
if (s == 0) then
    if (associated(o)) then
        call __module_4_prif_prif_deallocate_coarray(__cac_o__coarray_handle, s)
        if (s == 0) then
            nullify (o)
        end if
    else
        s = 1
    end if
end if
if (s == 0) then
    if (associated(q)) then
        call __module_4_prif_prif_deallocate_coarray(__cac_q__coarray_handle, s)
        if (s == 0) then
            nullify (q)
        end if
    else
        s = 1
    end if
end if
call __module_4_prif_prif_stop(.false.)

contains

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
    subroutine __module_4_prif_prif_deallocate_coarray(coarray_handle, stat, errmsg, errmsg_alloc)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_deallocate_coarray
end interface

interface
    subroutine __module_4_prif_prif_error_stop(quiet, stop_code_int, stop_code_char)
        logical(1), intent(in) :: quiet
        character(len=*, kind=1), intent(in), optional :: stop_code_char
        integer(4), intent(in), optional :: stop_code_int
    end subroutine __module_4_prif_prif_error_stop
end interface

interface
    subroutine __module_4_prif_prif_init(stat)
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_init
end interface

interface
    subroutine __module_4_prif_prif_stop(quiet, stop_code_int, stop_code_char)
        logical(1), intent(in) :: quiet
        character(len=*, kind=1), intent(in), optional :: stop_code_char
        integer(4), intent(in), optional :: stop_code_int
    end subroutine __module_4_prif_prif_stop
end interface

interface
    subroutine __module_4_prif_prif_sync_all(stat, errmsg, errmsg_alloc)
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_sync_all
end interface

interface
    subroutine __module_4_prif_prif_this_image_no_coarray(team, this_image)
        type(__module_4_prif_prif_team_type), intent(in), optional :: team
        integer(4), intent(out) :: this_image
    end subroutine __module_4_prif_prif_this_image_no_coarray
end interface

integer(4) function lcompilers_prif_this_image()
    call __module_4_prif_prif_this_image_no_coarray(this_image=lcompilers_prif_this_image)
end function lcompilers_prif_this_image

interface
    subroutine prif_coarray_cleanup_interface(handle) bind(c)
        type(prif_coarray_handle), intent(in), value :: handle
    end subroutine prif_coarray_cleanup_interface
end interface

end program coarray_allocate_01
