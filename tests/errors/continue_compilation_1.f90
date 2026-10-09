! If you need a function, put it into the module below and remove the same
! number of lines below the module to keep the rest of the lines in this file
! intact.
module continue_compilation_1_mod
    use, intrinsic :: ieee_arithmetic, only: ieee_class, ieee_quiet_nan, ieee_class_type
    type :: MyClass
        integer :: value
    contains
        procedure :: display
    end type MyClass

    type :: logger_type
    contains
        private
        procedure, public, pass(self) :: add_log_file
    end type logger_type

    type(MyClass), PROTECTED :: protected_module_my_class_obj

    ! Test for Missing Declaration:
    type :: ctx_missing_t
        procedure(f_missing), pointer, nopass :: fn => null()
    end type

    procedure(missing_global_interface), pointer :: p => null()

    interface assignment(=)
        module procedure assign_func_bad
        module procedure assign_wrong_nargs
        module procedure assign_bad_lhs
        module procedure assign_bad_rhs
    end interface
    
    interface operator(.op.)
        function op_clash_f(x) result(y)
            integer, intent(in) :: x
            integer :: y
        end function
    end interface
    type :: Base
        integer :: x
    end type Base

    interface frexp
    function frexp(x,n) result(r)
        real r
        real, intent(in), value :: x
        integer, intent(out) :: n
    end function frexp
    end interface frexp

    interface frexp_duplicate
    subroutine frexp(x,n)
        real r
        real, intent(in), value :: x
        integer, intent(out) :: n
    end subroutine frexp
    end interface
    
    type, extends(Base) :: Derived
        real :: r
    end type Derived

    type :: type_t
    end type type_t


    type, extends(MyClass) :: derived_binding; contains; procedure :: display => display_override; end type  ! {Error} Type bound procedure 'display' of 'derived_binding' overriding the binding of the same name in 'myclass' must take 2 arguments, not 3
contains

    integer function statement_function_name_conflict()
        statement_function_name_conflict(argument) = 0
    contains
        integer function argument()
        end function
    end function
    subroutine my_undefined_type_test()
        implicit none
        type(another_undefined_type) :: s3_in_subroutine
    end subroutine my_undefined_type_test

    subroutine my_func(x, y)
        integer, intent(in) :: x, y
        print *, "hi"
    end subroutine

    subroutine display(self, extra_arg)
        class(MyClass), intent(in) :: self
        integer, intent(in) :: extra_arg
        print *, "Value in object:", self%value
    end subroutine display

    subroutine add_log_file(self, filename, unit)
        class(logger_type), intent(inout) :: self
        character(*), optional :: filename
        integer :: unit
        filename = "lfortran"
        unit = 10
    end subroutine add_log_file

    subroutine s(c) bind(c)
        use iso_c_binding
        character(len=2, kind=c_char), intent(in) :: c
    end subroutine s

    subroutine ubound_assumed_size(a, b, c)
        real :: a(*)       
        real :: b(*)   
        real :: c(10, *)
        
        print *, ubound(a, 1)
        print *, ubound(b)
        print *, ubound(c, 2)
    end subroutine

    subroutine assumed_size_star_pos_1(a)
        real, intent(in) :: a(*, 10)
    end subroutine

    subroutine assumed_size_star_pos_2(a)
        real :: a(*, 10)
    end subroutine

    subroutine proc_param(p)
        procedure(ubound_assumed_size) :: p
    end subroutine proc_param

    subroutine modify_and_deallocate(s)
        character(5), allocatable :: s
        deallocate(s)
    end subroutine modify_and_deallocate

    subroutine intrinsic_polymorphic(generic)
        class(*), intent(in) :: generic
        print *, trim(generic)
        print *, adjustl(generic)
        print *, adjustr(generic)
        print *, len_trim(generic)
    end subroutine intrinsic_polymorphic

    integer function assign_func_bad(lhs, rhs)
        integer, intent(out) :: lhs
        integer, intent(in)  :: rhs
        assign_func_bad = rhs
    end function assign_func_bad

    subroutine assign_wrong_nargs(lhs)
        integer, intent(out) :: lhs
    end subroutine assign_wrong_nargs

    subroutine assign_bad_lhs(lhs, rhs)
        integer, intent(in)  :: lhs
        integer, intent(in)  :: rhs
    end subroutine assign_bad_lhs

    subroutine assign_bad_rhs(lhs, rhs)
        integer, intent(out) :: lhs
        integer, intent(out) :: rhs
    end subroutine assign_bad_rhs
    subroutine slash_init_warning_paths()
        enum, bind(c)
            enumerator :: red/1/
        end enum
        type(MyClass), save :: slash_x/MyClass(1)/
        integer, save :: slash_y/2/
    end subroutine slash_init_warning_paths

    function dummy_func() result(r)
        integer :: r
        r = 42
    end function dummy_func

    subroutine dummy_sub()
       print *, "dummy subroutine"
    end subroutine dummy_sub

    subroutine proc_ptr_error_tests()
        implicit none
        procedure(), pointer :: pf1
        pf1 => dummy_sub

        procedure(sub_test), pointer :: pf2
        pf2 => dummy_func
    end subroutine proc_ptr_error_tests
    subroutine display_override(self, a, b); class(derived_binding), intent(in) :: self; integer, intent(in) :: a, b; end subroutine
    function op_clash_f(x) result(y)
        integer, intent(in) :: x
        integer :: y
        y = x
    end function op_clash_f













end module


! Only put declarations and statements here, no subroutines (those go above).
program continue_compilation_1
    use continue_compilation_1_mod
    implicit integer(a-f), real(e-z)

    ! Put declarations below without empty lines
    integer :: a(3), b(3), b1(3, 3), a3(3, 3, 3), b4(3, 3, 3, 3), a5, c5, i, arr1(3), arr2(2, 3), arr3(2, 1, 3)
    character :: a1(3, 3)
    logical :: a2(3, 3), mask1(3), mask2(2, 3), mask3(2, 1, 3), mask4(3, 2), mask5(2, 3, 1), y
    integer(kind=8) :: b5
    real(8) :: y1
    real :: z1
    integer, parameter :: i1 = 2
    character(len=5) :: string = "hello"
    character(len=1) :: set(2) = ["l", "h"]
    integer :: q1
    real :: r1
    character :: c1
    complex :: c = (1.0, 2.0)
    real a_real(0)
    integer, allocatable ::  shape_(:), arr4(:), arr5(:)
    integer, dimension(2, 3) :: matrix
    integer, dimension(4) :: source = [1, 2, 3, 4]
    allocate(shape_(2))
    real :: v
    character(10) :: str
    character(3), parameter :: ar1 = repeat(["abc", "#^1", "123"], [1, 2, 3])
    integer, parameter :: zero = 0
    integer :: x = 1
    real :: adwf = .true.
    integer, volatile :: volatile_var
    dimension array(3)
    double precision array
    integer , dimension(3) :: array
    type(logger_type) :: logger
    integer :: unit
    character(len=100) :: filename
    type(MyClass), parameter :: myclass_array(2) = [1, MyClass(10)]
    type(MyClass), parameter :: myclass_array2(2) = [MyClass(1), MyClass(q1)]
    character(width=10) :: str_c_1
    character(len=10, len=20) :: str_c_2
    character(len=10, 1) :: str_c_3
    character(1, len=20) :: str_c_4
    character(:), allocatable :: z_01(2)
    integer, dimension(:,:), allocatable :: arr_size
    logical :: mask_size(size(arr_size))
    integer, protected :: protected_attr_var
    integer, parameter, protected :: protected_parameter_var
    type(MyClass) :: v1, v2, v3
    type(MyClass) :: arr(3)
    integer :: n = 2
    type :: matrix
      integer :: elements(n)
    end type
    type(bspline_3d) :: s3_in_program
    integer :: j2, i2, k2(2), x2(2), y2(3)    
    integer::tt = b'01' * 3
    integer :: fmt_i1, fmt_i2, fmt_i3 ! for issue #8925
    integer, allocatable :: allocate_int = 1
    character(:), allocatable :: allocate_char = "H"
    intrinsic :: not_real
    call sub(not_real)
    integer :: param_arr(3) = [5, 10, 15]
    integer, parameter :: param_minloc = minloc(param_arr, 1, [.false., .false., .false.])
    integer :: cc_a3(2) = [2, 3]
    integer :: cc_temp3(2)
    integer :: cc_i0 = 1
    integer :: cc_a4(2)
    integer :: cc_temp4(5)
    integer :: cc_i1 = 1
    character(10) :: strx
    type(MyClass), parameter :: uninitialized_param_local
    type(MyClass) :: err_obj1 = non_existent_symbol
    type(MyClass) :: err_obj2 = my_func
    integer :: non_parameter_var = 5
    type(MyClass) :: err_obj3 = non_parameter_var
    type(MyClass) :: err_obj4 = myclass_array
    type(MyClass) :: err_obj5 = uninitialized_param_local

    ! Unary defined operator with missing procedure
    interface operator(.bad.)
        module procedure bad_op
    end interface

    integer :: bad_x
    type(ieee_class_type) :: ieee_cls
    type(Base) :: base_var
    type(Derived) :: derived_var
    class(type_t) :: inst_tt
    real(8), parameter :: erfc_param = erfc(40.12_8)
    integer :: arr_idl(4)
    contiguous :: contig_not_declared
    contiguous :: MyClass
    class(Derived), allocatable :: derived_cls
    integer, parameter :: z(1) = 2
    integer, parameter :: qval(2) = reshape([7, 8], -[z])
    integer :: u
    type matrix(n)
        integer, len :: n
        real :: data(n)
    end type
    type(MyClass) :: eoshift_derived_array(1), eoshift_derived_result(1)
    contiguous :: contig_later_type
    type :: contig_later_type
        integer :: x
    end type contig_later_type







    character(0), allocatable :: alloc_ch01
    ! Use the space above to insert new declarations, and remove the line, so
    ! that the lines below do not shift, to keep the diff minimal.
    !
    ! Only put statements below. If you need to call a function, put it into a
    ! module above.
    print 1+2
    a = 1
    print *, a(10)
    a5 = 8
    b5 = 12_8
    c5 = 2

    !loop_test
    do i=1,3
       i = i + 1
       print*,i
    end do
    !maskl_incorrect_bit_size
    print*, maskl(63)
    !maskr_incorrect_bit_size
    print*, maskr(63)
    !maskl_negative
    print*, maskl(-24)
    !maskr_negative
    print*, maskr(-24)
    !matrix_matmul_01
    print *, matmul(a1, b1)
    !matrix_matmul_02
    print *, matmul(b1, a1)
    !matrix_matmul_03
    print *, matmul(a2, b1)
    !matrix_matmul_04
    print *, matmul(a3, b1)
    !matrix_matmul_05
    print *, matmul(b1, b4)
    !matrix_matmul_06
    print *, matmul(a, b)
    !matrix_transpose_01
    print *, transpose(a)
    !merge_bits_comp
    print *, merge_bits(8, 12_8, 2)
    !merge_bits_run
    print *, merge_bits(a5, b5, c5)

    !Does not work correctly : Issue: #5469 -------------
    ! !max_01
    ! y1 = 5.2d0
    ! z1 = 9.0
    ! print *, max(y1, z1)
    ! !max_02
    ! print *, max(b5, a5)
    ! !min_01
    ! print *, min(y1, z1)
    ! !min_02
    ! print *, min(b5, a5)
    !------------------------------

    !modulo_01
    print *, modulo(1, 0)
    !more_kwargs_than_acceptable_to_subroutine
    call my_func(y=1, x=2, z=1)

    !nint_overflow
    print*, nint(1e12_8)
    print*, nint(1000000000000.0000000000000000d0)
    ! open_invalid_kwarg1
    OPEN(file="numbers", hello="world")
    !parameter_01
    i1 = 3
    print*,i1
    call FLUSH(1, 2)

    print*, verify(string, set, kind= [4, 4] )
    print *, and([1, 2, 3], [1, 2, 3])

    print *, dshiftl(1, 2, 34)
    print *, dshiftl(1, 2, -2)

    print *, dshiftr(1, 2, 34)
    print *, dshiftr(1, 2, -2)

    print *, selected_int_kind([1,2,3])
    print *, selected_real_kind([1,2,3])
    print *, selected_char_kind(['c', 'a', 'b'])

    arr1 = reshape([1, 2, 3], [3])
    arr2 = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    arr3 = reshape([1, 2, 3, 4, 5, 6], [2, 1, 3])
    mask1 = reshape([.true., .false., .true.], [3])
    mask2 = reshape([.true., .false., .true., .true., .false., .true.], [2, 3])
    mask3 = reshape([.true., .false., .true., .true., .false., .true.], [2, 1, 3])

    print *, sum(arr1, dim = 2)
    print *, sum(arr1, dim = -1)
    print *, sum(arr1, mask = mask1, dim = 2)
    print *, sum(arr1, mask = mask1, dim = -1)

    print *, product(arr2, dim = 3)
    print *, product(arr2, dim = -1)
    print *, product(arr2, mask = mask2, dim = 3)
    print *, product(arr2, mask = mask2, dim = -1)

    print *, iparity(arr3, dim = 4)
    print *, iparity(arr3, dim = -1)
    print *, iparity(arr3, mask = mask3, dim = 4)
    print *, iparity(arr3, mask = mask3, dim = -1)

    if (q1) q1 = 1
    if (r1) r1 = 1.0
    if (c1) c1 = 'a'

    mask4 = reshape([.true., .false., .true., .true., .false., .true.], [3, 2])
    mask5 = reshape([.true., .false., .true., .true., .false., .true.], [2, 3, 1])

    print *, sum(arr1, mask2)
    print *, sum(arr2, mask3, 2)
    print *, iparity(arr2, mask4)
    print *, iparity(arr3, mask5, 3)

    ! argument_not_a_variable
    print *, present(a + 1)

    ! argument_not_optional
    print *, present(a)

    print *, pack([1, 2, 3], [.true., .true., .true., .true.])

    print *, reshape("hello", [2, 3])
    print *, reshape(.true., [2, 3])
    print *, reshape([1, 2, 3, 4], "hello")
    print *, reshape([1, 2, 3, 4], .false.)

    print *, reshape([1, 2, 3, 4], [2, 3])

    ! Division by zero
    print *, 1/0
    print *, x/zero
    print *, v**str
    print *, str**v

    print *, shiftl(2, 34)
    print *, shiftl(2, -3)
    print *, shiftr(2, 34)
    print *, shiftr(2, -3)
    print *, rshift(2, 34)
    print *, rshift(2, -3)

    print *, sum([c1])
    print *, product([c1])
    print *, minval([c])
    print *, maxval([c])

    print *, sum(q1)
    print *, product(r1)
    print *, minval(q1)
    print *, maxval(r1)
    
    print *, sum([1, 2, 3], mask = [1, 2, 3])
    z1 = y 

    print *, reshape([1, 2, 3, 4, 5, 6], [2, 3], 0)
    print *, reshape([1, 2, 3, 4, 5, 6], [2, 3], [0], 0)
    print *, reshape([1, 2, 3, 4, 5, 6], [2, 3], [1.2])
    print *, reshape([1, 2, 3, 4, 5, 6], [2, 3], [0_8])

    print *, reshape([1, 2, 3, 4, 5, 6], [2, 3], order = [1.0, 2.0])
    print *, reshape([1, 2, 3, 4, 5, 6], [2, 3], order = [2, 3])
    print *, a(b'01':2)
    print *, count(1)
    print *, count([2])
    print *, a(1:2:b'10')
    a_real = [logical::]
    print *,size(a_real)
    print *, dummy_sub()
    print *, iparity(["a", "b"])
    print *, parity(["a", "b"])
    print *, string(1:6)
    shape_ = [2, 3]
    matrix = reshape(source, shape_, pad=[0])

    deallocate(shape_)

    ! c is Complex
    print *, c%mymember
    ! c1 is Character
    print *, c1%mymember
    print *, string(1:Z'100000003')
    print *, present(x,x)
    print *, present()
    print *, ieor(x)
    print *, ieor()
    print *, min(c, c)
    exit
    cycle
    ! calling function with less arguments
    call my_func(10)
    call my_func()
    ! checking for self argument too 
    type(MyClass) :: obj
    obj%value = 42
    call obj%display()
    ! checking source in allocate
    allocate(arr4(5), source=[1, 2, 3])
    allocate(arr4(5), source=v)
    allocate(arr4(3), source=reshape([1, 2, 3, 4, 5, 6], [2, 3]))
    allocate(arr4, source=7)

    call logger % add_log_file(filename=filename)
    call logger % add_log_file()

    allocate(arr5, status=q1)
    allocate(arr5, mold = arr4)

    print *, ["aa", "aaa"]
    cc_a3 = cc_temp3(cc_i0:cc_i0)
    print *, pack(arr2, mask1)
    print *, size(cc_a3)
    ! assigning to a *PROTECTED* struct instance member, not allowed
    protected_module_my_class_obj%value = 42
    cc_a4 = cc_temp4(cc_i1+1:cc_i1+1)
    arr = [type(MyClass) :: v1, v2, v3]
    print *, size(cc_a4)
    arr = [NonExistingType :: v1, v2, v3]

    !Data Statements with different number of arguments on LHS and RHS
    data j2, x2, (y2(i2), i2=1,3), k2 / 1,2,3,4,5,6,7,3*8 /

    q1: do q1 = 1, 3
        print *, q1
    end do q1

    ! Test assigned format WRITE 
    ASSIGN 0012 TO fmt_i1
    0012 FORMAT (" **** ASSIGN FORMAT NUMBER TO INTEGER VARIABLE ****" )
    WRITE (6, fmt_i1)

    ! Test assigned format PRINT 
    assign 100 to fmt_i2
    100 format (A)
    print fmt_i2, "test"

    ! Test assigned format READ 
    assign 13 to fmt_i3
    13 format ()
    read (5, fmt_i3)

    !passing non procedure to procedure parameter
    call proc_param(42)

    x = 9010
    read (*, end=x) x
    read (*, end=9011.0) x
    x = 9012
    read (*, err=x) x
    read (*, err=9013.0) x
    write (*, end=9014) x
9014 continue
    write (*, err=9015) x
9015 continue

    read(*, *, end=999) x   
    read(*, *, err=500) x
    
    OPEN(unit=10, recl=10, recl=20)
    OPEN(unit=10, recl=10.5)

    i = 1
    print *, string(i,i)
    
    allocate(strx)
    strx = "hello12345"
    call modify_and_deallocate(strx)
    print *, allocated(strx)

    call intrinsic_polymorphic("  Hello World  ")

    OPEN(unit=10, encoding="UTF-8", encoding="UTF-8")
    OPEN(unit=10, encoding=10)

    character(len=10) :: str_var
    read(str_var, rec=1) x
    write(str_var, rec=1) x
    read(unit=10, rec=1, rec=2) y
    write(unit=10, rec=1, rec=2) y
    read(10, rec=1.5) y
    write(10, rec=2.5) y

    ! unary defined operator with no matching function
    bad_x = .bad. 10
    bad_x = 5 .op. 3
    ieee_cls = ieee_class(0.0)
    b = (ieee_cls == ieee_quiet_nan)

    integer, intent(out) :: out_intent
    integer, intent(in) :: in_intent
    
    base_var = derived_var

    type :: container(rk, ik)
        integer, kind :: rk
        integer, kind :: ik
        integer(kind=ik)  :: i_val(20)
        real(kind=rk)     :: r_val(20)
    end type container

    type(container(4)) :: obj1
    type(container) :: obj2
    call set_caller(1)
    arr_idl = (i, i = 1, 4)
    integer :: minloc_shape_mismatch = minloc([2, 1, 3], 1, [.true., .false.])
    integer :: maxloc_shape_mismatch = maxloc([2, 1, 3], 1, [.true., .false.])
    write (*, "(a)", advance="hello") "Dothraki culture"
    print *, sum(arr1, dim = mask1)
    print*, ieee_is_nan(1.0)
    open(unit=7, decimal=1, decimal="comma")
    open(unit=7, decimal="POINT", decimal="comma")
    integer :: char_len_var = 10
    character(len = char_len_var) :: char_nonconst
    interface undeclared_iface
        module procedure undeclared_proc  ! {Error} Symbol 'undeclared_proc' not declared
    end interface
    eoshift_derived_result = eoshift(eoshift_derived_array, 1)
    integer, parameter :: n2 = "abc"
    type(MyClass) :: ptr_src_no_target
    type(MyClass), pointer :: ptr_requires_target => ptr_src_no_target
    type(Base), target :: ptr_tgt_base
    type(MyClass), pointer :: ptr_type_mismatch => ptr_tgt_base
    a(1) = .true.
    derived_cls = base_var
    call print_len_non_char("  Hello World  ")
    print  *, 9.99e+99
    a5 = missing_required_arg_func()
    integer :: m = 7
    dimension :: m(3)
    open(newunit=u, file="test.dat", status="replace", asynchronous=1)
    open(newunit=u, file="test.dat", status="replace", asynchronous="yes", asynchronous="no")
    integer :: eoshift_bad_shift(2, 2)
    eoshift_bad_shift = 1
    b1 = eoshift(b1, eoshift_bad_shift)
    contains
    subroutine test_uminus_struct()
        use continue_compilation_1_mod, only: MyClass
        implicit none
        type(MyClass) :: tt
        print *, -tt
        print *, +tt
    end subroutine



    subroutine sub(f)
        interface
            function f(x)
                integer :: x, f
            end function
        end interface
    end subroutine
    subroutine sub_do_undeclared()
        implicit none
        integer :: n(3)
        do k = 1, 3
            n(k) = 42
        end do
    end subroutine
    subroutine sub_real_logical_init()
        implicit none
        real :: adwf = .true.
    end subroutine
    subroutine sub_abs_array_index()
        implicit none
        integer(4) :: arr1(3) = [2471095, 820012001, 39024800]
        if (abs(arr1)(1) /= 2471095) error stop
    end subroutine

    subroutine print_len_non_char(generic)
        implicit none
        class(*), intent(in) :: generic
        integer :: a
        a = 5
        print *, len(generic)
        print *, len(a)
    end subroutine print_len_non_char

    subroutine sub_write_unit_bad_type()
        implicit none
        real :: r
        write(unit=r, fmt=*) "hello"  ! {Error} `unit` must be of type Integer or Character
    end subroutine sub_write_unit_bad_type

    subroutine sub_array_constant_character_to_integer()
        implicit none
        integer :: x(3)
        x = [character(len=3) :: "aa", "bb", "aa"]
    end subroutine sub_array_constant_character_to_integer

    subroutine Z_01_sub()
        integer,allocatable  :: x(3)
        integer,pointer  :: y(3)
    end subroutine

    integer function missing_required_arg_func(stat)
        integer, intent(out) :: stat
        missing_required_arg_func = 0
        stat = 0
    end function
    subroutine sub_common_block_nonconstant_lower_bound(n)
        implicit none
        integer, intent(in) :: n
        integer :: arr(n:10)
        common /common_nonconstant_lower_bound/ arr
    end subroutine sub_common_block_nonconstant_lower_bound

    subroutine sub_common_block_nonconstant_upper_bound(n)
        implicit none
        integer, intent(in) :: n
        integer :: arr(1:n)
        common /common_nonconstant_upper_bound/ arr
    end subroutine sub_common_block_nonconstant_upper_bound
    
    subroutine select_case_array_bound()
        implicit none
        integer :: n
        n = 1
        select case (n)
        case (:[2])
        end select
    end subroutine
    subroutine bindc_optional_value(a) bind(c)
        implicit none
        integer, optional, value :: a
    end subroutine
    subroutine sub_alternate_return_intrinsic()
        call cpu_time(*1)
1       continue
    end subroutine 
    subroutine sync_all_stat_wrong_type()
        implicit none
        character(len=10) :: cstat
        sync all (stat=cstat)  ! {Error} `stat` argument of `sync all` must be of type integer
    end subroutine
    subroutine sync_all_errmsg_wrong_type()
        implicit none
        integer :: imsg
        sync all (errmsg=imsg)  ! {Error} `errmsg` argument of `sync all` must be of type character
    end subroutine
    subroutine sync_all_stat_array()
        implicit none
        integer :: astat(3)
        sync all (stat=astat)  ! {Error} `stat` argument of `sync all` must be scalar
    end subroutine
    subroutine sync_all_stat_undeclared()
        implicit none
        sync all (stat=nosuch)  ! {Error} Variable 'nosuch' is not declared
    end subroutine
    subroutine assumed_size_to_pointer_dummy(x)
        integer :: x(*)
        call ptr_sink(x)  ! {Error} actual argument for 'x' cannot be an assumed-size array
    end subroutine
    subroutine ptr_sink(x)
        integer, pointer :: x(..)
    end subroutine
    subroutine select_case_complex()
        implicit none
        complex :: nn
        select case (nn)
        case default
        end select
    end subroutine
    subroutine select_case_real()
        implicit none
        real :: x
        select case (x)
        case default
        end select
    end subroutine

    subroutine lexical_intrinsic_nondefault_character()
        implicit none
        character(kind=4) :: glyph
        print *, lge("a", glyph)  
        print *, lgt("a", glyph)  
        print *, lle(glyph, "z")  
        print *, llt(glyph, "z")  
    end subroutine

    subroutine c_loc_default_component_initializer()
        use iso_c_binding, only: c_loc, c_ptr
        integer, target :: target_value
        type :: holder
            type(c_ptr) :: ptr = c_loc(target_value)
        end type
    end subroutine

    subroutine spread_dim_out_of_range()
        implicit none
        integer :: a(3)
        a = [1,2,3]
        print *, spread(a, 5, 2)
    end subroutine

    subroutine merge_kind_mismatch()
        implicit none
        integer(kind=8) :: a
        integer(kind=4) :: b
        a = 1
        b = 2
        print *, merge(a, b, .true.)
    end subroutine

    subroutine co_max_complex_arg()
        implicit none
        complex :: z
        call co_max(z)
    end subroutine

    subroutine cosum_invalid_argument_type()
        implicit none
        logical :: mask
        call co_sum(mask)
    end subroutine

    subroutine duplicate_statement_label()
1000    continue
1000    continue
    end subroutine

    subroutine select_type_nonpolymorphic()
        implicit none
        integer :: a
        select type (a)
        type is (integer)
            print *, a
        end select
    end subroutine
    subroutine character_kind_mismatch()
        implicit none
        character(kind=1) :: c1
        character(kind=4) :: c4
        print *, min(c1, c4)
    end subroutine

    subroutine sub_undefined_goto_label()
        implicit none
        goto 20  ! {Error} Label 20 is not defined
    end subroutine

    subroutine length_specifier_non_character()
        implicit none
        integer :: i*2
    end subroutine

    subroutine assumed_size_to_assumed_shape_forward(items)
        implicit none
        integer :: items(*)
        call consume_assumed_shape(items)  ! {Error} actual argument for 'items' cannot be an assumed-size array
    end subroutine
    subroutine consume_assumed_shape(items)
        implicit none
        integer :: items(:)
    end subroutine
    subroutine assumed_size_to_assumed_shape_function_forward(items)
        implicit none
        integer :: items(*)
        print *, consume_assumed_shape_function(items)  ! {Error} actual argument for 'items' cannot be an assumed-size array
    end subroutine
    integer function consume_assumed_shape_function(items)
        implicit none
        integer :: items(:)
        consume_assumed_shape_function = size(items)
    end function
    subroutine associate_boz_target()
        associate (y => z'1') 
        end associate
    end subroutine

    subroutine data_type_mismatch()
        implicit none
        integer :: x
        data x / "abc" /
    end subroutine
    subroutine norm2_error()
        real :: x
        x = norm2(1.0)
        x = norm2([1, 2])
        x = norm2([1.0, 2.0], dim=2)
    end subroutine

    subroutine type_used_before_declared_local()
        implicit none
        type(t_pair_local) :: x
        type :: t_pair_local
            integer :: i
            real :: x
        end type
    end subroutine type_used_before_declared_local

    subroutine real_unsupported_kind_01()
        print *, real(1., 666)
    end subroutine

    ! The AST keeps the source order, so with `--continue-compilation` the
    ! AST -> ASR visitors see the `use` and `implicit` statements below in
    ! their (invalid) position rather than hoisted to the front. The parser
    ! reports the ordering errors, the visitors must cope with the raw order.
    subroutine decl_order_after_decl()
        integer :: decl_order_first
        use iso_fortran_env, only: int32
        implicit none
        integer(int32) :: decl_order_second
        decl_order_second = decl_order_first
    end subroutine
    subroutine equivalence_nonconstant_subscript()
        implicit none
        integer :: a(3), b(3), i
        equivalence (a(i), b(1))  ! {Error} equivalence array bounds and subscripts must be constant
    end subroutine equivalence_nonconstant_subscript

    subroutine equivalence_common_scalar_array_element()
        implicit none
        integer :: cs, arr(3)
        common /equivalence_common_scalar/ cs
        equivalence (cs, arr(2))  ! {Error} EQUIVALENCE cannot extend common block /equivalence_common_scalar/ before its first storage unit
    end subroutine equivalence_common_scalar_array_element

    subroutine equivalence_common_array_overrun()
        implicit none
        real :: first, second, alias(4)
        common /equivalence_common_overrun/ first, second
        equivalence (first, alias(1))  ! extends the block past its end, which is allowed
    end subroutine equivalence_common_array_overrun
    subroutine set_caller(this)
        class(MyClass) :: this
    end subroutine

    subroutine findloc_character_kind_mismatch()
        implicit none
        character(kind=4, len=1) :: names(1)
        character(kind=1, len=1) :: key
        print *, findloc(names, key)
    end subroutine

    subroutine implied_do_loop_variable_not_integer()
        implicit none
        real :: r_idx
        real :: values(3)
        values = [(real(r_idx), r_idx = 1, 3)]  ! {Error} The implied do loop variable 'r_idx' must be a scalar integer, not real(4)
        print *, values(1)
    end subroutine

    subroutine character_kind_mixing_concat()
        implicit none
        character(kind=4, len=3) :: wide
        character(len=3) :: narrow
        wide = 4_"abc"
        narrow = "xyz"
        print *, wide // narrow  ! {Error} operands of // must be character with the same kind, found character(4) and character(1)
    end subroutine

    subroutine character_kind_mixing_compare()
        implicit none
        character(kind=4, len=3) :: wide
        character(len=3) :: narrow
        wide = 4_"abc"
        narrow = "xyz"
        if (wide == narrow) print *, "eq"  ! {Error} operands of comparison operator '==' must be character with the same kind, found character(4) and character(1)
    end subroutine

    subroutine character_literal_kind_not_supported()
        implicit none
        character(len=4) :: s
        s = 3_"abc"  ! {Error} kind 3 is not supported for character, only 1 and 4 are
    end subroutine

    subroutine intrinsic_type_member_not_found()
        implicit none
        type :: itm_t
            complex :: c
            character(len=5) :: s
            integer :: i
        end type itm_t
        type :: itm_outer_t
            type(itm_t) :: in
        end type itm_outer_t
        type(itm_t) :: d
        type(itm_outer_t) :: o
        print *, d%c%bogus  ! {Error} Complex variable 'c' only has %re, %im, and %kind members, not 'bogus'
        print *, d%s%bogus  ! {Error} Character variable 's' only has %len and %kind members, not 'bogus'
        print *, d%i%bogus  ! {Error} Variable 'i' doesn't have any member named, 'bogus'.
        print *, o%in%c%bogus  ! {Error} Complex variable 'c' only has %re, %im, and %kind members, not 'bogus'
    end subroutine

    subroutine character_maxval_dim_mask_not_supported()
        implicit none
        character(len=3) :: c(2,2), r(2), s
        c = 'abc'
        r = maxval(c, dim=1)  ! {Error} `dim` and `mask` arguments to `MaxVal` are not implemented yet for arrays of character type
        r = minval(c, dim=1)  ! {Error} `dim` and `mask` arguments to `MinVal` are not implemented yet for arrays of character type
        s = maxval(c, mask=.false.)  ! {Error} `dim` and `mask` arguments to `MaxVal` are not implemented yet for arrays of character type
        s = minval(c, mask=.false.)  ! {Error} `dim` and `mask` arguments to `MinVal` are not implemented yet for arrays of character type
    end subroutine

    ! Fortran 2023 conditional expressions, ( cond ? a : b ). C1004 requires
    ! the arms to agree in declared type, kind type parameters and rank, and
    ! R1002 requires the condition to be a scalar logical expression.
    subroutine conditional_expr_arm_type_mismatch()
        implicit none
        integer :: x
        x = ( .true. ? 1 : 1.0 )  ! {Error} the arms of a conditional expression must have the same type and kind
    end subroutine

    subroutine conditional_expr_arm_kind_mismatch()
        implicit none
        integer(4) :: a
        integer(8) :: b, x
        character(kind=1, len=2) :: c1
        character(kind=4, len=2) :: c4
        character(len=2) :: c
        logical(4) :: l4
        logical(8) :: l8, l
        a = 1; b = 2
        x = ( .true. ? a : b )  ! {Error} the arms of a conditional expression must have the same type and kind
        c1 = "ab"; c4 = 4_"ab"
        c = ( .true. ? c1 : c4 )  ! {Error} the arms of a conditional expression must have the same type and kind
        l4 = .true.; l8 = .false.
        l = ( .true. ? l4 : l8 )  ! {Error} the arms of a conditional expression must have the same type and kind
    end subroutine

    subroutine conditional_expr_arm_rank_mismatch()
        implicit none
        integer :: a, b(2)
        a = 1; b = 2
        print *, ( .true. ? a : b )  ! {Error} the arms of a conditional expression must have the same rank
    end subroutine

    subroutine conditional_expr_arm_declared_type_mismatch()
        implicit none
        type :: cond_base
            integer :: n
        end type
        type, extends(cond_base) :: cond_ext
            integer :: m
        end type
        type(cond_base) :: b
        type(cond_ext) :: e
        b = cond_base(1); e = cond_ext(2, 3)
        print *, ( .true. ? e : b )  ! {Error} the arms of a conditional expression must have the same declared type
    end subroutine

    subroutine conditional_expr_condition_not_logical()
        implicit none
        integer :: x
        x = ( 1 ? 2 : 3 )  ! {Error} the condition of a conditional expression must be logical
    end subroutine

    subroutine conditional_expr_condition_not_scalar()
        implicit none
        logical :: m(2)
        integer :: a(2), b(2)
        m = .true.
        a = 1; b = 2
        print *, ( m ? a : b )  ! {Error} the condition of a conditional expression must be scalar
    end subroutine

    ! A conditional expression produces a value, so it is neither a target nor
    ! a pointer (R1033 requires a data-target).
    subroutine conditional_expr_pointer_assignment()
        implicit none
        integer, target :: a, b
        integer, pointer :: p
        a = 1; b = 2
        p => ( .true. ? a : b )  ! {Error} a conditional expression cannot be a pointer assignment target
    end subroutine

    ! A conditional expression is a primary (R1001), but 10.1.11 and 10.1.12
    ! enumerate the primaries a specification expression and a constant
    ! expression may contain, and a conditional expression is in neither list.
    ! The parenthesized alternative in those lists is the R1001 form
    ! `( expr )`, which is a different alternative of primary from R1002.
    ! Each declaration below is rejected, so its entity is deliberately left
    ! unused: referring to it would only add a cascading "not declared" error.
    subroutine conditional_expr_in_init_expr()
        implicit none
        integer, parameter :: cx = ( .true. ? 1 : 0 )  ! {Error} a conditional expression is not allowed in a constant expression
        integer :: cy = ( .true. ? 1 : 0 )  ! {Error} a conditional expression is not allowed in a constant expression
    end subroutine

    subroutine conditional_expr_in_kind()
        implicit none
        integer(kind = ( .true. ? 4 : 8 )) :: ck  ! {Error} a conditional expression is not allowed in a constant expression
        character(kind = ( .true. ? 1 : 4 ), len = 2) :: cc  ! {Error} a conditional expression is not allowed in a constant expression
    end subroutine

    subroutine conditional_expr_in_specification_expr(n)
        implicit none
        integer, intent(in) :: n
        character(len = ( n>0 ? n : 1 )) :: cs  ! {Error} a conditional expression is not allowed in a specification expression
        integer :: ca( ( n>0 ? n : 1 ) )  ! {Error} a conditional expression is not allowed in a specification expression
    end subroutine

    subroutine derived_type_constructor_argument_errors()
        implicit none
        type :: plain_t
            integer :: value
        end type
        type :: parameterized_t(k)
            integer, kind :: k
            integer :: value
        end type
        print *, parameterized_t(4, 8)(1)  ! {Error} too many arguments in parameterized derived type constructor
        print *, parameterized_t(4)(1, 2)  ! {Error} too many arguments in parameterized derived type constructor
        print *, plain_t(1, 2)  ! {Error} too many arguments in derived type constructor
        print *, parameterized_t(4, 1, 2)  ! {Error} too many arguments in derived type constructor
    end subroutine

    ! Intrinsic assignment of an array constructor to a scalar. With a
    ! defined assignment(=) in scope this is legal (see integration test
    ! defined_assignment_02.f90); without one it stays an error.
    subroutine array_constructor_to_scalar()
        implicit none
        integer :: i
        i = [1, 2, 3]  ! {Error} ArrayInitalizer expressions can only be assigned array references
    end subroutine

    ! Keep the unsupported character kind declarations last: a rejected
    ! declaration makes the symbol table visitor skip the program units that
    ! follow it, which would hide the errors expected above.
    subroutine character_kind_not_supported()
        implicit none
        character(kind=2, len=4) :: a  ! {Error} kind 2 is not supported for character, only 1 and 4 are
        character(kind=3, len=4) :: b  ! {Error} kind 3 is not supported for character, only 1 and 4 are
        character(kind=8, len=4) :: c  ! {Error} kind 8 is not supported for character, only 1 and 4 are
    end subroutine
end program

! A syntax error inside a module makes the parser skip the erroneous
! declaration and keep the rest of the module. The symbol table visitor then
! skips the program units that depend on the discarded declaration, so the body
! visitor must not assume their symbols exist.
module module_error_recovery_1
    type :: t_recovery
    contains
      foo    end type t_recovery
contains
    pure function foo(self, x) result(res)
      class(t_recovery), intent(in) :: self
      real, intent(in) :: x(:)
      real :: res(size(x))
    end function foo
end module

! An arm of a conditional expression is an ordinary expression, so a call in
! it is still a call made by the enclosing procedure (15.7).
module conditional_expr_purity_1
    implicit none
contains
    integer function conditional_expr_impure()
        print *, "side effect"
        conditional_expr_impure = 1
    end function

    pure integer function conditional_expr_pure(c)
        logical, intent(in) :: c
        conditional_expr_pure = ( c ? 1 : conditional_expr_impure() )  ! {Error} Call to impure procedure 'conditional_expr_impure' is not allowed inside a PURE procedure
    end function
end module

! A statement label is a positive integer, so a leading zero is not a label at
! all and must be rejected by the tokenizer.
subroutine zero_statement_label_1()
    implicit none
    0 print *, "unreachable"  ! {Error} Zero is not a valid statement label
end subroutine

! A type bound procedure of a derived type declared outside a module must
! still name a module procedure or an external procedure with an explicit
! interface. Two program units declaring a derived type of the same name with
! the same binding must each be diagnosed on their own.
subroutine binding_outside_module_1
    type :: t_binding_outside_module
    contains
        procedure, pass(this) :: binding_outside_module_proc  ! {Error} 'binding_outside_module_proc' must be a module procedure or an external procedure with an explicit interface
    end type t_binding_outside_module
end subroutine binding_outside_module_1

subroutine binding_outside_module_2
    type :: t_binding_outside_module
    contains
        procedure, pass(this) :: binding_outside_module_proc  ! {Error} 'binding_outside_module_proc' must be a module procedure or an external procedure with an explicit interface
    end type t_binding_outside_module
end subroutine binding_outside_module_2

! `decimal=` on a data transfer statement takes a character value, and like any
! other specifier it may appear at most once in the control list.
subroutine decimal_specifier_1()
    implicit none
    write(*, *, decimal=1) 1.0
    write(*, *, decimal="POINT", decimal="COMMA") 1.0
end subroutine

! A common block fixes the storage of its variables, so equivalencing two of
! them either contradicts that layout or associates two different blocks.
module equivalence_two_commons_1
    implicit none
contains
    subroutine equivalence_two_common_arrays()
        real :: lhs(4), rhs(4)
        common /equivalence_two_commons/ lhs, rhs
        equivalence (lhs(1), rhs(1))  ! {Error} equivalence between two common block variables is not allowed
    end subroutine
end module

! A `type(...)` entity can only be initialized with a value of its own type.
module init_type_mismatch_1
    implicit none
    type :: init_mismatch_a_t
        integer :: h = 0
    end type
    type :: init_mismatch_b_t
        integer :: h = 0
    end type
    type(init_mismatch_a_t), parameter :: init_mismatch_pa = init_mismatch_a_t(1)
    integer, parameter :: init_mismatch_ip = 3
    type(init_mismatch_b_t) :: init_mismatch_mv = init_mismatch_pa  ! {Error} type mismatch in initialization
contains
    subroutine init_type_mismatch_local()
        type(init_mismatch_b_t) :: x = init_mismatch_pa  ! {Error} type mismatch in initialization
        type(init_mismatch_a_t) :: y = init_mismatch_ip  ! {Error} type mismatch in initialization
        type(integer) :: i = init_mismatch_pa  ! {Error} type mismatch in initialization
    end subroutine
end module

! Initializing an entity from an imported parameter does not make a module
! export the parameter's type, whether it was imported under another name or
! only inside a procedure.
module imported_init_export_a
    implicit none
    type :: imported_init_t
        integer :: i = 0
    end type
    type(imported_init_t), parameter :: imported_init_z = imported_init_t(7)
end module

module imported_init_export_b
    use imported_init_export_a, only: imported_init_u => imported_init_t, imported_init_z
    implicit none
    type(imported_init_u) :: imported_init_mv = imported_init_z
contains
    integer function imported_init_local()
        use imported_init_export_a, only: imported_init_t, imported_init_z
        type(imported_init_t) :: x = imported_init_z
        imported_init_local = x%i
    end function
end module

subroutine imported_init_no_export()
    use imported_init_export_b
    implicit none
    type(imported_init_t) :: y  ! {Error} derived type `imported_init_t` is not defined
end subroutine

! A structure constructor argument is the value of its component, so an array
! argument must have the component's rank and extents.
subroutine structure_constructor_argument_shape_1()
    implicit none
    type :: t_constructor_shape
        integer :: a(3)
        integer :: s
        integer :: m(2, 2)
    end type
    type(t_constructor_shape), parameter :: p1 = &
        t_constructor_shape([1, 2], 1, reshape([1, 2, 3, 4], [2, 2]))  ! {Error} component 'a' has extent 3 in dimension 1, but the structure constructor argument has extent 2
    type(t_constructor_shape) :: v1 = t_constructor_shape([1, 2, 3], [1, 2], reshape([1, 2, 3, 4], [2, 2]))  ! {Error} component 's' has rank 0, but the structure constructor argument has rank 1
    type(t_constructor_shape) :: v2
    integer :: b(2), c(3, 2)
    b = 1
    c = 1
    v2 = t_constructor_shape(b, 1, reshape([1, 2, 3, 4], [2, 2]))  ! {Error} component 'a' has extent 3 in dimension 1, but the structure constructor argument has extent 2
    v2 = t_constructor_shape([1, 2, 3], 1, c)  ! {Error} component 'm' has extent 2 in dimension 1, but the structure constructor argument has extent 3
    v2 = t_constructor_shape(c, 1, reshape([1, 2, 3, 4], [2, 2]))  ! {Error} component 'a' has rank 1, but the structure constructor argument has rank 2
end subroutine

! `null()` is a disassociated pointer or an unallocated allocatable, so it
! cannot be the value of a component that is neither.
subroutine structure_constructor_null_component_1()
    implicit none
    type :: t_null_inner
        integer :: k
    end type
    type :: t_null_component
        integer :: x
        type(t_null_inner) :: in
        character(len=2) :: c
        integer, pointer :: p
    end type
    type(t_null_component), parameter :: p1 = t_null_component(null(), t_null_inner(1), "ab", null())  ! {Error} null() cannot be the value of component 'x' of type integer(4), which is neither a pointer nor allocatable
    type(t_null_component) :: v1 = t_null_component(1, null(), "ab", null())  ! {Error} null() cannot be the value of component 'in' of type type(t_null_inner), which is neither a pointer nor allocatable
    type(t_null_component) :: v2
    v2 = t_null_component(1, t_null_inner(1), c=null(), p=null())  ! {Error} null() cannot be the value of component 'c' of type character(len=2), which is neither a pointer nor allocatable
end subroutine

subroutine structure_constructor_null_component_2()
    implicit none
    type :: t_null_inner_2
        integer :: k
    end type
    type :: t_null_array_component
        real(8) :: x(2)
        type(t_null_inner_2) :: ins(3, 2)
    end type
    type(t_null_array_component) :: v1 = t_null_array_component(null(), t_null_inner_2(1))  ! {Error} null() cannot be the value of component 'x' of type real(8), dimension(2), which is neither a pointer nor allocatable
    type(t_null_array_component) :: v2
    v2 = t_null_array_component(1.0d0, ins=null())  ! {Error} null() cannot be the value of component 'ins' of type type(t_null_inner_2), dimension(3, 2), which is neither a pointer nor allocatable
end subroutine

! `c_null_ptr` and `c_null_funptr` are valid for a plain `type(c_ptr)` or
! `type(c_funptr)` component, but `null()` is not.
subroutine structure_constructor_null_component_3()
    use iso_c_binding, only: c_ptr, c_funptr, c_null_ptr, c_null_funptr
    implicit none
    type :: t_null_c_component
        integer :: h
        type(c_ptr) :: p = c_null_ptr
        type(c_funptr) :: f = c_null_funptr
    end type
    type(t_null_c_component), parameter :: p1 = t_null_c_component(1, null())  ! {Error} null() cannot be the value of component 'p' of type type(c_ptr), which is neither a pointer nor allocatable
    type(t_null_c_component) :: v1
    v1 = t_null_c_component(1, c_null_ptr, f=null())  ! {Error} null() cannot be the value of component 'f' of type type(c_funptr), which is neither a pointer nor allocatable
end subroutine

! The same for a parameterized derived type and for an extended type, whose
! parent components come first.
subroutine structure_constructor_null_component_4()
    use iso_c_binding, only: c_ptr, c_null_ptr
    implicit none
    type :: t_null_c_pdt(k)
        integer, kind :: k
        integer(k) :: h
        type(c_ptr) :: p = c_null_ptr
    end type
    type :: t_null_c_base
        integer :: h
        type(c_ptr) :: q = c_null_ptr
    end type
    type, extends(t_null_c_base) :: t_null_c_ext
        type(c_ptr) :: p
    end type
    type(t_null_c_pdt(4)) :: a
    type(t_null_c_ext) :: e
    a = t_null_c_pdt(4)(h=1, p=null())  ! {Error} null() cannot be the value of component 'p' of type type(c_ptr), which is neither a pointer nor allocatable
    e = t_null_c_ext(1, c_null_ptr, null())  ! {Error} null() cannot be the value of component 'p' of type type(c_ptr), which is neither a pointer nor allocatable
end subroutine

! `null()` for an integer component of a parameterized derived type.
subroutine structure_constructor_null_component_5()
    implicit none
    type :: t_null_int_pdt(k)
        integer, kind :: k
        integer(k) :: h
        integer :: j
    end type
    type(t_null_int_pdt(4)) :: a
    a = t_null_int_pdt(4)(null(), 2)  ! {Error} null() cannot be the value of component 'h' of type integer(4), which is neither a pointer nor allocatable
    a = t_null_int_pdt(4)(h=null(), j=2)  ! {Error} null() cannot be the value of component 'h' of type integer(4), which is neither a pointer nor allocatable
end subroutine

! A null constant whose type the component does not accept: `c_null_ptr` for
! an integer or real component, and `null(mold)` with a mold of another type.
subroutine structure_constructor_null_component_6()
    use iso_c_binding, only: c_null_ptr, c_null_funptr
    implicit none
    type :: t_null_mismatch
        integer, pointer :: ip
        integer, allocatable :: ia(:)
        real, pointer :: rp
        integer :: h
        real :: r
    end type
    type :: t_null_mismatch_pdt(k)
        integer, kind :: k
        integer(k) :: h
    end type
    type(t_null_mismatch) :: v
    type(t_null_mismatch_pdt(4)) :: a
    integer, pointer :: ip
    v = t_null_mismatch(c_null_ptr, null(), null(), 1, 1.0)  ! {Error} type mismatch in structure constructor: a null value of type type(c_ptr) cannot be the value of component 'ip' of type integer(4)
    v = t_null_mismatch(null(), c_null_ptr, null(), 1, 1.0)  ! {Error} type mismatch in structure constructor: a null value of type type(c_ptr) cannot be the value of component 'ia' of type integer(4), dimension(:)
    v = t_null_mismatch(null(), null(), null(ip), 1, 1.0)  ! {Error} type mismatch in structure constructor: a null value of type integer(4) cannot be the value of component 'rp' of type real(4)
    v = t_null_mismatch(null(), null(), null(), c_null_ptr, 1.0)  ! {Error} type mismatch in structure constructor: a null value of type type(c_ptr) cannot be the value of component 'h' of type integer(4)
    v = t_null_mismatch(null(), null(), null(), 1, r=c_null_funptr)  ! {Error} type mismatch in structure constructor: a null value of type type(c_ptr) cannot be the value of component 'r' of type real(4)
    a = t_null_mismatch_pdt(4)(c_null_ptr)  ! {Error} type mismatch in structure constructor: a null value of type type(c_ptr) cannot be the value of component 'h' of type integer(4)
end subroutine

subroutine derived_type_scalar_broadcast_parameter_array_oob()
    implicit none
    type :: t_scalar_broadcast_oob
        integer :: h
    end type
    type(t_scalar_broadcast_oob), parameter :: a(2) = t_scalar_broadcast_oob(7)
    type(t_scalar_broadcast_oob), parameter :: b(0:1) = t_scalar_broadcast_oob(8)
    type(t_scalar_broadcast_oob), parameter :: c(0:1, -2:-1) = t_scalar_broadcast_oob(9)
    integer, parameter :: k1 = a(3)%h  ! {Error} Array index 3 is out of bounds (1 to 2) in dimension 1
    integer, parameter :: k2 = a(0)%h  ! {Error} Array index 0 is out of bounds (1 to 2) in dimension 1
    integer, parameter :: k3 = a(-1)%h  ! {Error} Array index -1 is out of bounds (1 to 2) in dimension 1
    integer, parameter :: k4 = b(-1)%h  ! {Error} Array index -1 is out of bounds (0 to 1) in dimension 1
    integer, parameter :: k5 = c(0, 0)%h  ! {Error} Array index 0 is out of bounds (-2 to -1) in dimension 2
end subroutine

module scalar_struct_array_shape_errors_1
    implicit none
contains
    subroutine scalar_struct_array_assumed_size(a)
        type :: scalar_shape_t
            integer :: i
        end type
        type(scalar_shape_t) :: a(*) = scalar_shape_t(1)  ! {Error} array of derived type initialized with a scalar structure constructor must have constant explicit shape
    end subroutine

    subroutine scalar_struct_array_nonconstant_extent(n)
        integer, intent(in) :: n
        type :: scalar_shape_t
            integer :: i
        end type
        type(scalar_shape_t) :: a(n) = scalar_shape_t(1)  ! {Error} array of derived type initialized with a scalar structure constructor must have constant explicit shape
    end subroutine
end module

subroutine associate_constant_selector_assignment()
    implicit none
    type :: associate_const_a_t
        integer :: x
    end type
    type :: associate_const_b_t
        type(associate_const_a_t) :: a
        integer :: y
    end type
    type(associate_const_b_t), parameter :: pb = associate_const_b_t(associate_const_a_t(10), 30)
    type(associate_const_b_t), parameter :: pba(1) = [associate_const_b_t(associate_const_a_t(11), 31)]

    associate (q => pb)
        q = associate_const_b_t(associate_const_a_t(1), 2)  ! {Error} Cannot assign to a constant variable
    end associate

    associate (q => pb)
        q%a%x = 5  ! {Error} Cannot assign to a constant variable
    end associate

    associate (r => pb%a)
        r%x = 6  ! {Error} Cannot assign to a constant variable
    end associate

    associate (q => pba)
        q(1)%a%x = 7  ! {Error} Cannot assign to a constant variable
    end associate
end subroutine

subroutine associate_nested_constant_selector_assignment()
    implicit none
    type :: associate_nested_const_a_t
        integer :: x
    end type
    type :: associate_nested_const_b_t
        type(associate_nested_const_a_t) :: a
        integer :: y
    end type
    type(associate_nested_const_b_t), parameter :: pb = associate_nested_const_b_t(associate_nested_const_a_t(10), 30)
    type(associate_nested_const_b_t), parameter :: pba(1) = [associate_nested_const_b_t(associate_nested_const_a_t(11), 31)]

    associate (q => pb)
        associate (r => q)
            r%y = 88  ! {Error} Cannot assign to a constant variable
        end associate
    end associate

    associate (q => pb)
        associate (r => q%a)
            r%x = 99  ! {Error} Cannot assign to a constant variable
        end associate
    end associate

    associate (q => pb)
        associate (r => q%a%x)
            r = 77  ! {Error} Cannot assign to a constant variable
        end associate
    end associate

    associate (q => pba)
        associate (r => q(1))
            r%a%x = 66  ! {Error} Cannot assign to a constant variable
        end associate
    end associate

    associate (q => pb)
        associate (r => q)
            associate (s => r)
                s%y = 55  ! {Error} Cannot assign to a constant variable
            end associate
        end associate
    end associate
end subroutine

subroutine associate_parameter_array_selector_assignment()
    implicit none
    type :: associate_param_array_a_t
        integer :: x
    end type
    type :: associate_param_array_b_t
        type(associate_param_array_a_t) :: a
        integer :: y
    end type
    type(associate_param_array_b_t), parameter :: pba(2) = [ &
        associate_param_array_b_t(associate_param_array_a_t(11), 31), &
        associate_param_array_b_t(associate_param_array_a_t(12), 32)]
    integer :: i

    i = 1

    associate (r => pba(1))
        r = associate_param_array_b_t(associate_param_array_a_t(1), 2)  ! {Error} Cannot assign to a constant variable
    end associate

    associate (r => pba(i))
        r = associate_param_array_b_t(associate_param_array_a_t(1), 2)  ! {Error} Cannot assign to a constant variable
    end associate

    associate (r => pba(1:2))
        r(1) = associate_param_array_b_t(associate_param_array_a_t(1), 2)  ! {Error} Cannot assign to a constant variable
    end associate

    associate (r => pba(1)%a)
        r = associate_param_array_a_t(1)  ! {Error} Cannot assign to a constant variable
    end associate

    associate (r => pba(1)%a%x)
        r = 1  ! {Error} Cannot assign to a constant variable
    end associate
end subroutine

subroutine cptr_funptr_mismatch()
    use iso_c_binding, only: c_ptr, c_funptr, c_null_ptr, c_null_funptr
    implicit none
    type(c_ptr) :: cp
    type(c_funptr) :: fp
    type :: cptr_funptr_t
        type(c_ptr) :: p
        type(c_funptr) :: f
    end type
    type(cptr_funptr_t) :: v
    cp = c_null_funptr  ! {Error} Type mismatch in assignment, the types must be compatible
    fp = c_null_ptr  ! {Error} Type mismatch in assignment, the types must be compatible
    v = cptr_funptr_t(c_null_funptr, c_null_funptr)  ! {Error} type mismatch in structure constructor: a null value of type type(c_funptr) cannot be the value of component 'p' of type type(c_ptr)
    v = cptr_funptr_t(c_null_ptr, c_null_ptr)  ! {Error} type mismatch in structure constructor: a null value of type type(c_ptr) cannot be the value of component 'f' of type type(c_funptr)
end subroutine

subroutine cptr_funptr_intrinsic_result_mismatch()
    use iso_c_binding, only: c_int, c_ptr, c_funptr, c_loc, c_funloc
    implicit none
    interface
        subroutine cptr_funptr_bindc_target() bind(c)
            import
        end subroutine
        function returns_c_ptr_for_mismatch() result(r)
            import c_ptr
            type(c_ptr) :: r
        end function
    end interface
    integer(c_int), target :: x
    type(c_ptr) :: cp
    type(c_funptr) :: fp
    fp = c_loc(x)  ! {Error} Type mismatch in assignment, the types must be compatible
    cp = c_funloc(cptr_funptr_bindc_target)  ! {Error} Type mismatch in assignment, the types must be compatible
    fp = returns_c_ptr_for_mismatch()  ! {Error} Type mismatch in assignment, the types must be compatible
end subroutine

subroutine null_assignment_nonpointer_cptr()
    use iso_c_binding, only: c_ptr
    implicit none
    type(c_ptr) :: p
    p = null()  ! {Error} null() cannot be assigned to an entity of type type(c_ptr), which is not a pointer
end subroutine

subroutine pointer_component_constructor_target()
    use iso_c_binding, only: c_ptr, c_null_ptr
    implicit none
    type :: cptr_pointer_component_t
        type(c_ptr), pointer :: cp
    end type
    type :: integer_pointer_component_t
        integer, pointer :: ip
    end type
    integer :: v
    type(cptr_pointer_component_t) :: a
    type(integer_pointer_component_t) :: b
    a = cptr_pointer_component_t(c_null_ptr)  ! {Error} the value of pointer component 'cp' must be a pointer, a target or null()
    b = integer_pointer_component_t(1)  ! {Error} the value of pointer component 'ip' must be a pointer, a target or null()
    b = integer_pointer_component_t(v)  ! {Error} the value of pointer component 'ip' must be a pointer, a target or null()
end subroutine

subroutine cptr_component_constructor_type_mismatch()
    use iso_c_binding, only: c_ptr
    implicit none
    type :: payload_t
        integer :: k
    end type
    type :: cptr_component_t
        type(c_ptr) :: p
    end type
    type(payload_t), parameter :: payload = payload_t(1)
    type(cptr_component_t) :: a
    a = cptr_component_t(payload)  ! {Error} type mismatch in structure constructor: value of type type(payload_t) cannot be the value of component 'p' of type type(c_ptr)
    a = cptr_component_t(1)  ! {Error} type mismatch in structure constructor: value of type integer(4) cannot be the value of component 'p' of type type(c_ptr)
end subroutine

subroutine cfunptr_diagnostic_type_name()
    use iso_c_binding, only: c_funptr
    implicit none
    type(c_funptr) :: f
    call takes_integer(f)  ! {Error} Type mismatch in argument `x`: expected `integer(4)` but got `type(c_funptr)`
    if (f) print *, "bad"  ! {Error} Expected logical expression in if statement, but recieved type(c_funptr) instead
contains
    subroutine takes_integer(x)
        integer, intent(in) :: x
    end subroutine
end subroutine

subroutine null_initializer_nonpointer_integer()
    implicit none
    integer :: i = null()  ! {Error} null() cannot initialize 'i' of type integer(4), which is neither a pointer nor allocatable
end subroutine

subroutine null_initializer_nonpointer_cptr()
    use iso_c_binding, only: c_ptr
    implicit none
    type(c_ptr) :: p = null()  ! {Error} null() cannot initialize 'p' of type type(c_ptr), which is neither a pointer nor allocatable
end subroutine

subroutine null_initializer_nonpointer_component()
    implicit none
    type :: null_init_t
        integer :: k = null()  ! {Error} null() cannot initialize 'k' of type integer(4), which is neither a pointer nor allocatable
    end type
end subroutine

subroutine derived_type_constructor_too_many_null_args()
    implicit none
    type :: plain_t
        integer :: value
    end type
    type :: parameterized_t(k)
        integer, kind :: k
        integer :: value
    end type
    type(plain_t) :: pv = plain_t(1, null())  ! {Error} too many arguments in derived type constructor
    print *, plain_t(1, null())  ! {Error} too many arguments in derived type constructor
    print *, parameterized_t(4, 1, null())  ! {Error} too many arguments in derived type constructor
    print *, parameterized_t(4, null())(1)  ! {Error} too many arguments in parameterized derived type constructor
    print *, parameterized_t(4)(1, null())  ! {Error} too many arguments in parameterized derived type constructor
end subroutine

subroutine parent_component_keyword_conflicts()
    implicit none
    type :: pck_base_t
        integer :: x
    end type
    type, extends(pck_base_t) :: pck_e_t
        integer :: z
    end type
    type, extends(pck_e_t) :: pck_f_t
        integer :: w
    end type
    type(pck_e_t) :: e
    type(pck_e_t) :: ee(2)
    type(pck_base_t) :: arr(2)
    type(pck_f_t) :: f
    integer :: i
    e = pck_e_t(pck_base_t=pck_base_t(11), x=3, z=51)  ! {Error} component 'x' is already specified by the parent component 'pck_base_t'
    e = pck_e_t(x=3, pck_base_t=pck_base_t(11), z=51)  ! {Error} component 'x' is already specified, it cannot also be given by the parent component 'pck_base_t'
    e = pck_e_t(pck_base_t=42, z=51)  ! {Error} type mismatch in structure constructor: the parent component 'pck_base_t' requires a scalar value of type type(pck_base_t), not integer(4)
    e = pck_e_t(pck_base_t=arr, z=51)  ! {Error} type mismatch in structure constructor: the parent component 'pck_base_t' requires a scalar value of type type(pck_base_t), not type(pck_base_t), dimension(2)
    e = pck_e_t(pck_base_t=f, z=51)  ! {Error} type mismatch in structure constructor: the parent component 'pck_base_t' requires a scalar value of type type(pck_base_t), not type(pck_f_t)
    ee = [ (pck_e_t(pck_base_t=pck_make(i), z=i), i = 1, 2) ]  ! {Error} the value given for the parent component 'pck_base_t' must be a constant or a variable inside an implied do loop, it would otherwise be evaluated once for every component of 'pck_base_t'
contains
    function pck_make(i) result(res)
        integer, intent(in) :: i
        type(pck_base_t) :: res
        res = pck_base_t(i)
    end function
end subroutine

! `null()` is not permitted as the TARGET= argument to the `associated`
! intrinsic.
subroutine associated_null_target_in_continue_compilation_1()
    implicit none
    integer, pointer :: a(:)
    a => null()
    if (associated(a, null())) print *, "bad"  ! {Error} NULL() is not permitted as the TARGET= argument to 'associated'
end subroutine

! Fortran 2023 10.1.11: a specification expression is a restricted expression.
! An object designator is a permitted primary only when its base object is a
! dummy argument, is in a common block, or is made accessible by use or host
! association. A variable local to the same scoping unit is none of those, so
! it may not size another local or give one a length. A named constant, and an
! inquiry such as `size` or `len` about a local, stay permitted.
subroutine local_in_specification_expr_in_continue_compilation_1(n, s)
    implicit none
    integer, intent(in) :: n
    character(len=*), intent(in) :: s
    integer, parameter :: lse_p = 3
    type :: lse_t
        integer :: x
    end type
    type(lse_t), save :: lse_a(1) = lse_t(4)
    integer :: lse_m
    integer :: lse_c
    common /lse_blk/ lse_c
    integer :: ok_dummy(n)
    integer :: ok_common(lse_c)
    integer :: ok_param(lse_p)
    integer :: ok_inquiry(size(ok_dummy))
    character(len=n) :: ok_str
    character(len=len(ok_str)) :: ok_len
    character(len=len(s)) :: ok_assumed
    integer :: bad_member(lse_a(1)%x)  ! {Error} the variable 'lse_a' is local to this scoping unit, so it cannot appear in a specification expression
    integer :: bad_scalar(lse_m)  ! {Error} the variable 'lse_m' is local to this scoping unit, so it cannot appear in a specification expression
    character(len=lse_m) :: bad_len  ! {Error} the variable 'lse_m' is local to this scoping unit, so it cannot appear in a specification expression
    print *, size(ok_dummy), size(ok_param), size(ok_inquiry), size(ok_common)
    print *, len(ok_str), len(ok_len), len(ok_assumed)
end subroutine

! `w%u(2)` with `w` an array takes one element of the component out of every
! element of the base, so what it denotes is strided by the size of an element
! of `w`. Passing it to a procedure is now supported via copy-in/copy-out in
! `array_struct_temporary`, so these calls must not produce semantic errors.
! Keep this fixture intact so line numbers below do not shift.
!
subroutine element_of_array_component_as_argument_in_continue_compilation_1()
    implicit none
    type :: eac_t
        integer :: u(3)
    end type
    type(eac_t) :: w(2)
    w(1)%u = [1, 2, 3]
    w(2)%u = [4, 5, 6]
    print *, w%u(2)
    print *, size(w%u(2))
    call eac_inout(w%u(2))
    call eac_in(w%u(2))
contains
    subroutine eac_inout(a)
        integer, intent(inout) :: a(:)
        a = -a
    end subroutine
    subroutine eac_in(a)
        integer, intent(in) :: a(:)
        print *, a
    end subroutine
end subroutine

module partial_template_instantiation
    implicit none
    template tmpl {t}
        deferred type :: t
    contains
        function identity(x) result(y)
            type(t), intent(in) :: x
            type(t) :: y
            y = x
        end function
        function outer(x) result(y)
            type(t), intent(in) :: x
            type(t) :: y
            y = identity(x)
        end function
    end template
    instantiate tmpl {real}, only: outer_real => outer, missing_symbol  ! {Error} Symbol missing_symbol was not found
    instantiate tmpl {integer}, only: outer_integer => outer
end module

! The `optional` attribute given to `p` in `oas_a` applies only to that
! procedure; the dummy `p` of `oas_b` is still required.
subroutine optional_attribute_scope_in_continue_compilation_1()
    implicit none
    call oas_a()
    call oas_b()  ! {Error} Required argument `p` is missing in procedure call
contains
    subroutine oas_a(p)
        optional :: p
        integer :: p
        if (present(p)) print *, p
    end subroutine
    subroutine oas_b(p)
        integer :: p
        print *, p
    end subroutine
end subroutine

module template_scope_restrictions_m
    implicit none
    template unary{t, op}
        deferred type :: t
        deferred interface
            function op(x) result(value)
                type(t), intent(in) :: x
                type(t) :: value
            end function
        end interface
    end template
contains
    subroutine check_forward_restrictions()
        instantiate unary{integer, scalar}
        ! Check every restriction against the completed actual, not its provisional interface.
        instantiate unary{real, scalar}  ! {Error} Restriction type mismatch with provided function argument
        instantiate unary{integer, real_result}  ! {Error} Restriction type mismatch with provided function argument
        instantiate unary{integer, binary}  ! {Error} Number of arguments mismatch, restriction expects a function with 1 parameters, but a function with 2 parameters is provided
        instantiate unary{integer, assign_value}  ! {Error} The restriction argument assign_value should have a return value
    contains
        integer function scalar(x) result(value)
            integer, intent(in) :: x
            value = x
        end function
        real function real_result(x) result(value)
            integer, intent(in) :: x
            value = real(x)
        end function
        integer function binary(x, y) result(value)
            integer, intent(in) :: x, y
            value = x + y
        end function
        subroutine assign_value(x)
            integer, intent(in) :: x
        end subroutine
    end subroutine
end module

module template_scope_recovery_m
    implicit none
    template unary{t, op}
        deferred type :: t
        deferred interface
            function op(x) result(value)
                type(t), intent(in) :: x
                type(t) :: value
            end function
        end interface
        type :: holder
            type(t) :: value
        end type
    contains
        function apply(x) result(value)
            type(t), intent(in) :: x
            type(t) :: value
            value = op(x)
        end function
    end template
contains
    subroutine check_rejected_bodies()
        instantiate unary{real, scalar}, only: rejected_apply => apply, rejected_holder => holder ! {Error} Restriction type mismatch with provided function argument
        instantiate unary{integer, scalar}, only: apply_scalar => apply
        instantiate unary{integer, real_result}, only: apply_real_result => apply ! {Error} Restriction type mismatch with provided function argument
        instantiate unary{integer, binary}, only: apply_binary => apply ! {Error} Number of arguments mismatch, restriction expects a function with 1 parameters, but a function with 2 parameters is provided
        instantiate unary{integer, assign_value}, only: apply_assign_value => apply ! {Error} The restriction argument assign_value should have a return value
        integer, parameter :: offset = 20
        type(rejected_holder) :: item
        procedure(rejected_apply), pointer :: rejected_callback
        procedure(apply_scalar), pointer :: callback

        item%value = 1.0
        callback => apply_scalar
        if (scalar(2) /= 22) error stop
        if (apply_scalar(3) /= 23) error stop
        if (callback(4) /= 24) error stop
        print *, after_template_recovery_missing ! {Error} Variable 'after_template_recovery_missing' is not declared
    contains
        integer function scalar(x) result(value)
            integer, intent(in) :: x
            value = x + offset
        end function
        real function real_result(x) result(value)
            integer, intent(in) :: x
            value = real(x)
        end function
        integer function binary(x, y) result(value)
            integer, intent(in) :: x, y
            value = x + y
        end function
        subroutine assign_value(x)
            integer, intent(in) :: x
        end subroutine
    end subroutine
end module

module template_scope_templated_function_m
    implicit none
    template unary{op}
        deferred interface
            integer function op(x)
                integer, intent(in) :: x
            end function
        end interface
    contains
        integer function apply(x) result(value)
            integer, intent(in) :: x
            value = op(x)
        end function
    end template
contains
    subroutine check_templated_function()
        instantiate unary{abs}, only: rejected_function => apply ! {Error} templated procedure 'abs' cannot be used as a procedure argument
        instantiate unary{increment}, only: valid_function => apply
        if (valid_function(2) /= 3) error stop
        print *, after_templated_function_missing ! {Error} Variable 'after_templated_function_missing' is not declared
    contains
        template function abs{t}(x) result(value)
            deferred type :: t
            type(t), intent(in) :: x
            type(t) :: value
            value = x
        end function
        integer function increment(x) result(value)
            integer, intent(in) :: x
            value = x + 1
        end function
    end subroutine
end module

module template_scope_templated_subroutine_m
    implicit none
    template action{op}
        deferred interface
            subroutine op(x)
                integer, intent(inout) :: x
            end subroutine
        end interface
    contains
        subroutine apply(x)
            integer, intent(inout) :: x
            call op(x)
        end subroutine
    end template
contains
    subroutine actual(x)
        integer, intent(inout) :: x
        x = x + 10
    end subroutine
    subroutine check_templated_subroutine()
        instantiate action{op=actual}, only: rejected_subroutine => apply ! {Error} templated procedure 'actual' cannot be used as a procedure argument
        instantiate action{assign_value}, only: valid_subroutine => apply
        integer :: value
        value = 2
        call valid_subroutine(value)
        if (value /= 3) error stop
        print *, after_templated_subroutine_missing ! {Error} Variable 'after_templated_subroutine_missing' is not declared
    contains
        template subroutine actual{t}(x)
            deferred type :: t
            type(t), intent(inout) :: x
            x = x
        end subroutine
        subroutine assign_value(x)
            integer, intent(inout) :: x
            x = x + 1
        end subroutine
    end subroutine
end module

subroutine inherited_parent_component_keyword_conflicts()
    implicit none
    type :: ipck_base_t
        integer :: b1
    end type
    type, extends(ipck_base_t) :: ipck_der_t
        integer :: d1
    end type
    type, extends(ipck_der_t) :: ipck_der2_t
        integer :: e1
    end type
    type(ipck_der2_t) :: e
    e = ipck_der2_t(ipck_base_t=ipck_base_t(1), ipck_der_t=ipck_der_t(2, 3), e1=4)  ! {Error} component 'b1' is already specified, it cannot also be given by the parent component 'ipck_der_t'
    e = ipck_der2_t(ipck_der_t=ipck_der_t(2, 3), ipck_base_t=ipck_base_t(1), e1=4)  ! {Error} component 'b1' is already specified, it cannot also be given by the parent component 'ipck_base_t'
    e = ipck_der2_t(ipck_base_t=ipck_base_t(1), b1=2, d1=3, e1=4)  ! {Error} component 'b1' is already specified by the parent component 'ipck_base_t'
    e = ipck_der2_t(b1=2, ipck_base_t=ipck_base_t(1), d1=3, e1=4)  ! {Error} component 'b1' is already specified, it cannot also be given by the parent component 'ipck_base_t'
    e = ipck_der2_t(ipck_der_t=1.0, ipck_base_t=ipck_base_t(1), e1=3)  ! {Error} type mismatch in structure constructor: the parent component 'ipck_der_t' requires a scalar value of type type(ipck_der_t), not real(4)
end subroutine

! An EXIT statement without a construct name belongs to the innermost enclosing
! DO construct; a BLOCK or IF construct does not count, and it may not leave a
! DO CONCURRENT construct.
subroutine exit_without_construct_name_1()
    implicit none
    integer :: i, n
    n = 0
    block
        if (n == 0) exit  ! {Error} `exit` statements without a construct name cannot be outside of loops
        n = 1
    end block
    do concurrent (i = 1:3)
        block
            if (i == 2) exit  ! {Error} `exit` statements cannot leave a `do concurrent` loop
        end block
    end do
    do concurrent (i = 1:3)
        do n = 1, 3
            if (n == i) exit
        end do
    end do
end subroutine

module inline_intrinsic_template_arg_1
    implicit none
contains
    template function iita_g{f, t}(x, y) result(r)
        deferred type :: t
        interface
            pure elemental function f(a, b) result(c)
                import :: t
                type(t), intent(in) :: a, b
                type(t) :: c
            end function
        end interface
        type(t), intent(in) :: x, y
        type(t) :: r
        r = f(x, y)
    end function

    template function iita_h{f}(x, y) result(r)
        interface
            pure elemental function f(a, b) result(c)
                integer, intent(in) :: a, b
                logical :: c
            end function
        end interface
        integer, intent(in) :: x, y
        logical :: r
        r = f(x, y)
    end function
end module

subroutine inline_intrinsic_template_arg_errors()
    use inline_intrinsic_template_arg_1
    implicit none
    print *, iita_g{max, logical}(.true., .false.)  ! {Error} Arguments to max0 must be of real, integer or character type
    print *, iita_h{max}(1, 2)  ! {Error} Unapplicable types for intrinsic function max
    print *, iita_g{max, integer}(1, 2)
end subroutine

! The OPTIONAL and VALUE check also applies to a BIND(C) procedure that has
! internal procedures.
subroutine bindc_optional_value_contains(x) bind(c)  ! {Error} Variable `x` cannot have both the OPTIONAL and VALUE attribute because procedure `bindc_optional_value_contains` is BIND(C)
    implicit none
    integer, optional, value :: x
contains
    subroutine inner()
    end subroutine
end subroutine

module derived_type_nonconst_bound_in_continue_compilation_1_m
    implicit none
    integer :: dtncb_m = 3
    type :: dtncb_t
        ! `dtncb_m` is not a named constant, so `dtncb_m*2` is not constant
        integer :: b(dtncb_m*2)  ! {Error} Explicit shaped array with nonconstant bounds
    end type
end module

subroutine parameter_nonconstant_init()
    implicit none
    integer :: pnc_bla
    integer, parameter :: pnc_y1 = abs(pnc_bla)  ! {Error} Initialization of `pnc_y1` must reduce to a compile time constant.
    integer, parameter :: pnc_y2 = pnc_bla + 1  ! {Error} Initialization of `pnc_y2` must reduce to a compile time constant.
    print *, pnc_y1, pnc_y2
end subroutine

subroutine allocate_func_target_01()
    allocate(character(len=5) :: ALLOCATE_FUNC_TARGET_01)
end subroutine allocate_func_target_01

function func_alloc_target_01() result(res) bind(c)
    character(:), pointer :: res
end function func_alloc_target_01

module component_init_host_scope_in_continue_compilation_1_m
    implicit none
    integer :: cihs_h = 3
    type :: cihs_t
        ! a component initializer is evaluated in the host scope: `cihs_h`
        ! is the module variable, which is not a named constant
        integer :: cihs_h = cihs_h  ! {Error} Initialization of `cihs_h` must reduce to a compile time constant.
    end type
    type :: cihs_u
        integer :: cihs_a = 1
        integer :: cihs_b = cihs_a  ! {Error} component `cihs_a` cannot be referenced in a component declaration
    end type
    type :: cihs_v
        integer :: cihs_c(2) = 1
        integer :: cihs_d = cihs_c(1)  ! {Error} component `cihs_c` cannot be referenced in a component declaration
    end type
    type :: cihs_w
        integer :: cihs_n = 2
        integer :: cihs_e(cihs_n)  ! {Error} component `cihs_n` cannot be referenced in a component declaration
    end type
    type :: cihs_x
        integer :: cihs_k = 4
        real(cihs_k) :: cihs_f  ! {Error} component `cihs_k` cannot be referenced in a component declaration
    end type
    type :: cihs_y
        integer :: cihs_l = 3
        character(len=cihs_l) :: cihs_g  ! {Error} component `cihs_l` cannot be referenced in a component declaration
    end type
end module

subroutine intent_list_assignment_error(x, y)
    implicit none
    integer :: x, y
    intent(in) :: x, y
    y = 5  ! {Error} Cannot assign to an intent(in) variable `y`
end subroutine intent_list_assignment_error

subroutine intent_list_non_dummy_error(x)
    implicit none
    integer :: x, y
    intent(in) :: x, y  ! {Error} Intent attribute can only be applied to procedure arguments
end subroutine intent_list_non_dummy_error

subroutine intent_in_bound_before_decl_error(a, nz)
    implicit none
    real, dimension(nz) :: a
    integer, intent(in) :: nz
    nz = 5  ! {Error} Cannot assign to an intent(in) variable `nz`
    a = 1
end subroutine intent_in_bound_before_decl_error

subroutine reshape_zero_size_pad_error()
    implicit none
    print *, reshape([1, 2], [2, 2], pad=[integer::])  ! {Error} reshape accepts `pad` array of size zero only if `source` array size is greater than or equal to size specified by `shape` array
end subroutine reshape_zero_size_pad_error

subroutine pointer_assign_type_mismatch_error()
    implicit none
    type :: patm_s
        integer :: i
    end type
    type :: patm_o
        real :: r
    end type
    type(patm_s), pointer :: p
    type(patm_o), target :: y
    integer, pointer :: ip
    real, target :: r
    class(*), pointer :: q
    p => y  ! {Error} type mismatch in pointer assignment, the types must be compatible
    ip => r  ! {Error} type mismatch in pointer assignment, the types must be compatible
    p => q  ! {Error} type mismatch in pointer assignment, the types must be compatible
    ip => null(p)  ! {Error} type mismatch in pointer assignment, the types must be compatible
end subroutine pointer_assign_type_mismatch_error

subroutine pointer_assign_interface_mismatch_error()
    implicit none
    abstract interface
        real function paim_iface(x)
            real, intent(in) :: x
        end function
    end interface
    procedure(paim_iface), pointer :: fp
    real, target :: r
    integer, pointer :: ip
    character(len=5), target :: cs
    fp => paim_g  ! {Error} interface mismatch in procedure pointer assignment
    fp => r  ! {Error} type mismatch in pointer assignment, the types must be compatible
    ip => cs  ! {Error} type mismatch in pointer assignment, the types must be compatible
contains
    real function paim_g(n)
        integer, intent(in) :: n
        paim_g = n
    end function
end subroutine pointer_assign_interface_mismatch_error
subroutine namelist_object_before_decl_error
    implicit none
    namelist /nml_before_decl/ v  ! {Error} symbol 'v' in namelist 'nml_before_decl' must be declared before the namelist statement
    real :: v
end subroutine namelist_object_before_decl_error

subroutine namelist_object_before_decl_no_implicit_typing_error
    namelist /nml_before_decl_2/ w  ! {Error} symbol 'w' in namelist 'nml_before_decl_2' must be declared before the namelist statement (or enable implicit typing with --implicit-typing)
    real :: w
end subroutine namelist_object_before_decl_no_implicit_typing_error

! A common-block-object is a local variable of fixed size that has no storage
! of its own elsewhere (Fortran 2023 8.10.2).
subroutine common_object_dummy_error(d)
    implicit none
    integer :: d
    common /cc1_dummy_blk/ d  ! {Error} dummy argument 'd' cannot be in a common block
end subroutine common_object_dummy_error

subroutine common_object_parameter_error()
    implicit none
    integer, parameter :: k = 1
    common /cc1_parameter_blk/ k  ! {Error} named constant 'k' cannot be in a common block
end subroutine common_object_parameter_error

subroutine common_object_allocatable_error()
    implicit none
    integer, allocatable :: a(:)
    common /cc1_allocatable_blk/ a  ! {Error} allocatable variable 'a' cannot be in a common block
end subroutine common_object_allocatable_error

subroutine common_object_coarray_error()
    implicit none
    integer, save :: c[*]
    common /cc1_coarray_blk/ c  ! {Error} coarray 'c' cannot be in a common block
end subroutine common_object_coarray_error

module common_object_bindc_error_mod
    use iso_c_binding, only: c_int
    implicit none
    integer(c_int), bind(c, name="cc1_bound") :: b
    common /cc1_bindc_blk/ b  ! {Error} variable 'b' with the BIND attribute cannot be in a common block
end module common_object_bindc_error_mod

subroutine common_object_twice_error()
    implicit none
    integer :: x, y
    common /cc1_twice_blk/ x
    common /cc1_twice_blk/ x  ! {Error} variable 'x' is already in a common block
    common /cc1_other_blk/ y
    common /cc1_another_blk/ y  ! {Error} variable 'y' is already in a common block
end subroutine common_object_twice_error

subroutine common_object_char_len_error(n)
    implicit none
    integer, intent(in) :: n
    character(len=n) :: s
    common /cc1_char_len_blk/ s  ! {Error} character length of 's' in a common block must be a constant expression
end subroutine common_object_char_len_error

subroutine common_object_nonsequence_error()
    implicit none
    type :: cc1_plain_t
        integer :: i
    end type
    type(cc1_plain_t) :: v
    common /cc1_nonsequence_blk/ v  ! {Error} derived type variable 'v' in a common block must have the SEQUENCE or the BIND(C) attribute
end subroutine common_object_nonsequence_error

! SAVE and BIND(C) can only name a common block that the scoping unit declares.
subroutine common_save_undeclared_block_error()
    implicit none
    save /cc1_save_absent_blk/  ! {Error} common block /cc1_save_absent_blk/ is not declared by a COMMON statement of this scoping unit
end subroutine common_save_undeclared_block_error

module common_bind_undeclared_block_error_mod
    implicit none
    bind(c) :: /cc1_bind_absent_blk/  ! {Error} common block /cc1_bind_absent_blk/ is not declared by a COMMON statement of this scoping unit
end module common_bind_undeclared_block_error_mod

! EQUIVALENCE may extend a common block past its end, never before its first
! storage unit (Fortran 2023 8.10.3).
subroutine equivalence_before_common_origin_error()
    implicit none
    real :: x, a(2)
    common /cc1_origin_blk/ x
    equivalence (a(2), x)  ! {Error} EQUIVALENCE cannot extend common block /cc1_origin_blk/ before its first storage unit
end subroutine equivalence_before_common_origin_error

! A pointer or an allocatable variable cannot be an equivalence object, so
! EQUIVALENCE cannot put one in a common block (Fortran 2023 8.10.1).
subroutine equivalence_common_pointer_error()
    implicit none
    real :: x
    real, pointer :: p
    common /cc1_equivalence_pointer_blk/ x
    equivalence (p, x)  ! {Error} a pointer or an allocatable variable cannot be an equivalence object
end subroutine equivalence_common_pointer_error

subroutine equivalence_common_allocatable_error()
    implicit none
    real :: x
    real, allocatable :: a(:)
    common /cc1_equivalence_allocatable_blk/ x
    equivalence (a, x)  ! {Error} a pointer or an allocatable variable cannot be an equivalence object
end subroutine equivalence_common_allocatable_error

! A function result is not a variable of static storage that a common block
! could hold (Fortran 2023 8.10.2).
function common_object_result_error() result(r)
    implicit none
    integer :: r
    common /cc1_result_blk/ r  ! {Error} function result 'r' cannot be in a common block
    r = 1
end function common_object_result_error

! A name made accessible by use association cannot be an equivalence object,
! renamed or subscripted, whether or not its set is connected to a common
! block (Fortran 2023 8.10.1.1). Each such set is diagnosed once.
module cc1_equivalence_use_mod
    implicit none
    integer :: cc1_eu_cnt
    integer :: cc1_eu_arr(3)
end module cc1_equivalence_use_mod

subroutine equivalence_use_associated_error()
    use cc1_equivalence_use_mod, only: cc1_eu_cnt, cc1_eu_arr, cc1_eu_c => cc1_eu_cnt
    implicit none
    integer :: i, j, k, l
    common /cc1_equivalence_use_blk/ l
    equivalence (cc1_eu_cnt, i)  ! {Error} 'cc1_eu_cnt' is use-associated and cannot appear in an EQUIVALENCE statement
    equivalence (j, cc1_eu_c)  ! {Error} 'cc1_eu_c' is use-associated and cannot appear in an EQUIVALENCE statement
    equivalence (cc1_eu_arr(2), k)  ! {Error} 'cc1_eu_arr' is use-associated and cannot appear in an EQUIVALENCE statement
    equivalence (cc1_eu_cnt, l)  ! {Error} 'cc1_eu_cnt' is use-associated and cannot appear in an EQUIVALENCE statement
end subroutine equivalence_use_associated_error

block data equivalence_use_associated_block_data_error
    use cc1_equivalence_use_mod, only: cc1_eu_arr
    implicit none
    integer :: m
    common /cc1_equivalence_use_bd_blk/ m
    equivalence (m, cc1_eu_arr(1))  ! {Error} 'cc1_eu_arr' is use-associated and cannot appear in an EQUIVALENCE statement
end block data equivalence_use_associated_block_data_error

! A function reference through a dummy procedure or a procedure pointer checks
! its actual arguments against the interface of the procedure.
module cc1_proc_variable_call_mod
    implicit none
    abstract interface
        real function cc1_proc_variable_iface(a)
            real, intent(in) :: a
        end function cc1_proc_variable_iface
    end interface
contains
    real function cc1_proc_variable_call(f, i)
        procedure(cc1_proc_variable_iface) :: f
        integer, intent(in) :: i
        procedure(cc1_proc_variable_iface), pointer :: p
        p => f
        cc1_proc_variable_call = f(i)  ! {Error} Type mismatch in argument `a`: expected `real(4)` but got `integer(4)`.
        cc1_proc_variable_call = p(i)  ! {Error} Type mismatch in argument `a`: expected `real(4)` but got `integer(4)`.
    end function cc1_proc_variable_call
end module cc1_proc_variable_call_mod

! A function reference through a dummy procedure checks the number of its
! actual arguments against the interface of the procedure.
module cc1_proc_variable_count_mod
    use cc1_proc_variable_call_mod, only: cc1_proc_variable_iface
    implicit none
contains
    real function cc1_proc_variable_count(f)
        procedure(cc1_proc_variable_iface) :: f
        cc1_proc_variable_count = f(1.0, 2.0)  ! {Error} More actual than formal arguments in procedure call
        cc1_proc_variable_count = f()  ! {Error} Missing actual argument for argument 'a'
    end function cc1_proc_variable_count
end module cc1_proc_variable_count_mod

subroutine block_derived_type_bound_procedure()
    block
        type :: bdtbp_t
            integer :: a
        contains
            procedure, nopass :: bdtbp_get  ! {Error} type-bound procedures of a derived type defined in a BLOCK construct are not supported yet
        end type
    end block
end subroutine

! A non-logical `mask` of a reduction intrinsic is reported with the name of
! that intrinsic.
module cc1_reduction_mask_mod
    implicit none
contains
    subroutine cc1_reduction_mask()
        integer :: a(3)
        a = [1, 2, 3]
        print *, iany(a, mask=[1, 2, 3])  ! {Error} 'mask' argument of 'iany' intrinsic must be logical
        print *, iall(a, mask=[1, 2, 3])  ! {Error} 'mask' argument of 'iall' intrinsic must be logical
        print *, iparity(a, mask=[1, 2, 3])  ! {Error} 'mask' argument of 'iparity' intrinsic must be logical
        print *, product(a, mask=[1, 2, 3])  ! {Error} 'mask' argument of 'product' intrinsic must be logical
        print *, maxval(a, mask=[1, 2, 3])  ! {Error} 'mask' argument of 'maxval' intrinsic must be logical
    end subroutine cc1_reduction_mask
end module cc1_reduction_mask_mod

! A procedure pointer or a dummy procedure cannot have an elemental interface,
! such as the interface of a specific intrinsic function.
subroutine elemental_procedure_interface_error(f)
    implicit none
    intrinsic :: sin
    procedure(sin) :: f  ! {Error} dummy procedure 'f' cannot have an elemental interface
    procedure(sin), pointer :: fp  ! {Error} procedure pointer 'fp' cannot have an elemental interface
end subroutine elemental_procedure_interface_error

! Only specific intrinsic functions listed in Table 16.2 can be used as the
! interface in a procedure declaration statement.
subroutine unsupported_intrinsic_procedure_interface_error()
    implicit none
    intrinsic :: floor, min0
    procedure(floor) :: f  ! {Error} intrinsic procedure 'floor' is not allowed in a procedure declaration statement
    procedure(min0) :: g  ! {Error} intrinsic procedure 'min0' is not allowed in a procedure declaration statement
end subroutine unsupported_intrinsic_procedure_interface_error

! `procedure(real)`, `procedure(logical)` and `procedure(complex)` name a type
! as the interface, not the intrinsic function of that name.
subroutine type_spec_procedure_interface_error()
    implicit none
    procedure(real) :: f  ! {Error} procedure interface must be specified explicitly; use `procedure(interface_name)` or enable implicit interfaces with `--implicit-interface`
    procedure(logical) :: g  ! {Error} procedure interface must be specified explicitly; use `procedure(interface_name)` or enable implicit interfaces with `--implicit-interface`
    procedure(complex) :: h  ! {Error} procedure interface must be specified explicitly; use `procedure(interface_name)` or enable implicit interfaces with `--implicit-interface`
end subroutine type_spec_procedure_interface_error

! A procedure pointer component value in a module's specification part may
! name a module procedure defined later, but the module must define it.
module cc1_proc_component_undefined_target_mod
    implicit none
    abstract interface
        subroutine cc1_pcut_iface()
        end subroutine cc1_pcut_iface
    end interface
    type :: cc1_pcut_t
        procedure(cc1_pcut_iface), pointer, nopass :: pf => null()
    end type
    type(cc1_pcut_t) :: cc1_pcut_s = cc1_pcut_t(cc1_pcut_nosuch)  ! {Error} Variable 'cc1_pcut_nosuch' is not declared
contains
    subroutine cc1_pcut_defined()
    end subroutine cc1_pcut_defined
end module cc1_proc_component_undefined_target_mod

! A module procedure defined later and given to a procedure pointer component
! must match the component's interface, as one defined earlier must.
module cc1_proc_component_forward_mismatch_mod
    implicit none
    abstract interface
        subroutine cc1_pcfm_iface()
        end subroutine cc1_pcfm_iface
    end interface
    type :: cc1_pcfm_t
        procedure(cc1_pcfm_iface), pointer, nopass :: pf => null()
    end type
    type(cc1_pcfm_t) :: cc1_pcfm_s = cc1_pcfm_t(cc1_pcfm_f)  ! {Error} interface mismatch for procedure pointer component 'pf' in structure constructor
contains
    integer function cc1_pcfm_f()
        cc1_pcfm_f = 3
    end function cc1_pcfm_f
end module cc1_proc_component_forward_mismatch_mod

! An internal procedure named like a specific intrinsic function that its host
! defines after it is used as the interface is not supported yet.
subroutine later_internal_procedure_interface_error()
    implicit none
contains
    subroutine use_later_internal(x)
        real, intent(in) :: x
        procedure(cos) :: f  ! {Error} using the internal procedure 'cos', which is defined later, as a procedure interface is not supported yet
    end subroutine use_later_internal
    integer function cos(x)
        real, intent(in) :: x
        cos = 0
    end function cos
end subroutine later_internal_procedure_interface_error

! The `to` argument of `move_alloc` must be allocatable, type compatible with
! `from`, have the same kind and rank, and be polymorphic if `from` is
! polymorphic.
module cc1_move_alloc_mod
    implicit none
contains
    subroutine cc1_move_alloc()
        type :: mai_t
            integer :: k
        end type
        type :: mai_u
            integer :: k
        end type
        type :: mai_base
            integer :: x
        end type
        type, extends(mai_base) :: mai_child
        end type
        type(mai_t), allocatable :: mai_t_arr(:), mai_t_scl
        type(mai_u), allocatable :: mai_u_arr(:), mai_u_scl
        integer, allocatable :: mai_i_arr(:), mai_i_mat(:,:), mai_i_scl
        real, allocatable :: mai_r_arr(:)
        integer(8), allocatable :: mai_i8_arr(:)
        integer :: mai_fixed(2)
        class(*), allocatable :: mai_upoly
        class(mai_base), allocatable :: mai_poly_base
        type(mai_base), allocatable :: mai_base_scl
        class(mai_child), allocatable :: mai_poly_child
        integer, pointer :: mai_i_ptr(:)
        character(len=:, kind=1), allocatable :: mai_c1
        character(len=:, kind=4), allocatable :: mai_c4
        call move_alloc(mai_t_arr, mai_u_arr)  ! {Error} `to` argument of `move_alloc` must be type compatible with `from` argument, but `to` is type(mai_u) and `from` is type(mai_t)
        call move_alloc(mai_t_scl, mai_u_scl)  ! {Error} `to` argument of `move_alloc` must be type compatible with `from` argument, but `to` is type(mai_u) and `from` is type(mai_t)
        call move_alloc(mai_i_arr, mai_r_arr)  ! {Error} `to` argument of `move_alloc` must be type compatible with `from` argument, but `to` is real(4) and `from` is integer(4)
        call move_alloc(mai_i_arr, mai_i8_arr)  ! {Error} `to` argument of `move_alloc` must have the same kind as `from` argument, but `to` is integer(8) and `from` is integer(4)
        call move_alloc(mai_upoly, mai_i_scl)  ! {Error} `to` argument of `move_alloc` must be type compatible with `from` argument, but `to` is integer(4) and `from` is class(*)
        call move_alloc(mai_poly_base, mai_poly_child)  ! {Error} `to` argument of `move_alloc` must be type compatible with `from` argument, but `to` is class(mai_child) and `from` is class(mai_base)
        call move_alloc(mai_poly_base, mai_base_scl)  ! {Error} `to` argument of `move_alloc` must be polymorphic because `from` argument is polymorphic
        call move_alloc(mai_i_arr, mai_i_mat)  ! {Error} `from` and `to` arguments of `move_alloc` must have the same rank, but `from` has rank 1 and `to` has rank 2
        call move_alloc(mai_i_arr, mai_fixed)  ! {Error} `to` argument of `move_alloc` must be allocatable
        call move_alloc(mai_i_ptr, mai_i_arr)  ! {Error} `from` argument of `move_alloc` must be allocatable
        call move_alloc(mai_i_scl, mai_base_scl)  ! {Error} `to` argument of `move_alloc` must be type compatible with `from` argument, but `to` is type(mai_base) and `from` is integer(4)
        call move_alloc(mai_c1, mai_c4)  ! {Error} `to` argument of `move_alloc` must have the same kind as `from` argument, but `to` is character(kind=4) and `from` is character(kind=1)
    end subroutine cc1_move_alloc
end module cc1_move_alloc_mod

integer function later_internal_function_interface_error(x)
    implicit none
    real, intent(in) :: x
    procedure(tan) :: f  ! {Error} using the internal procedure 'tan', which is defined later, as a procedure interface is not supported yet
    later_internal_function_interface_error = 0
contains
    integer function tan(x)
        real, intent(in) :: x
        tan = 0
    end function tan
end function later_internal_function_interface_error

! A binding of a type declared in a module procedure to a module procedure
! defined later is added after the bindings of its extensions, which are still
! checked against it.
module later_binding_override_error_m
    implicit none
contains
    real function later_binding_get2()
        later_binding_get2 = 2
    end function
    integer function later_binding_h()
        type :: base
        contains
            procedure, nopass :: get => later_binding_get1
        end type
        type, extends(base) :: child
        contains
            procedure, nopass :: get => later_binding_get2  ! {Error} Type bound procedure 'get' of 'child' overriding the binding of the same name in 'base' must return i32, not r32
        end type
        type, extends(base) :: mid
        end type
        later_binding_h = later_binding_inner()
    contains
        integer function later_binding_inner()
            type, extends(mid) :: grandchild
            contains
                procedure, nopass :: get => later_binding_get2  ! {Error} Type bound procedure 'get' of 'grandchild' overriding the binding of the same name in 'base' must return i32, not r32
            end type
            later_binding_inner = 0
        end function
    end function
    integer function later_binding_get1()
        later_binding_get1 = 1
    end function
end module

! A named constant whose initializer is not a constant expression has no
! value; using it as a kind parameter does not concern templates.
subroutine cc1_valueless_kind_parameter()
    implicit none
    integer :: n
    integer, parameter :: k = n  ! {Error} Initialization of `k` must reduce to a compile time constant.
    real(k) :: x  ! {Error} the kind parameter `k` is not a constant expression
end subroutine cc1_valueless_kind_parameter

! A reference to a generic function that matches none of its specific procedures.
module generic_function_no_match_m
    implicit none
    interface generic_no_match
        module procedure generic_no_match_spec
    end interface
contains
    pure integer function generic_no_match_spec(y)
        integer, intent(in) :: y
        generic_no_match_spec = y
    end function
end module

subroutine generic_function_no_match_error(n)
    use generic_function_no_match_m, only: generic_no_match
    implicit none
    integer, intent(in) :: n
    integer :: a(generic_no_match(1.5, n))  ! {Error} no specific procedure of the generic 'generic_no_match' matches the arguments
    integer :: b(generic_no_match(z=n))  ! {Error} no specific procedure of the generic 'generic_no_match' matches the arguments
end subroutine

! A procedure given to a procedure pointer component whose interface is a
! module procedure defined later must match that interface.
module cc1_pclim_procs_mod
    implicit none
contains
    subroutine cc1_pclim_known_sub()
    end subroutine cc1_pclim_known_sub
    integer function cc1_pclim_known_func()
        cc1_pclim_known_func = 0
    end function cc1_pclim_known_func
end module cc1_pclim_procs_mod

module cc1_proc_component_later_interface_mismatch_mod
    use cc1_pclim_procs_mod, only: cc1_pclim_known_sub, cc1_pclim_known_func
    implicit none
    type :: cc1_pclim_func_t
        procedure(cc1_pclim_func), pointer, nopass :: pf => null()
    end type
    type :: cc1_pclim_sub_t
        procedure(cc1_pclim_sub), pointer, nopass :: pf => null()
    end type
    type(cc1_pclim_func_t) :: cc1_pclim_s1 = cc1_pclim_func_t(cc1_pclim_known_sub)  ! {Error} interface mismatch for procedure pointer component 'pf' in structure constructor
    type(cc1_pclim_sub_t) :: cc1_pclim_s2 = cc1_pclim_sub_t(pf=cc1_pclim_known_func)  ! {Error} interface mismatch for procedure pointer component 'pf' in structure constructor
contains
    integer function cc1_pclim_func()
        cc1_pclim_func = 0
    end function cc1_pclim_func
    subroutine cc1_pclim_sub()
    end subroutine cc1_pclim_sub
end module cc1_proc_component_later_interface_mismatch_mod

! A template between such a procedure and the end of the module does not
! discard the check.
module cc1_proc_component_later_interface_template_mod
    use cc1_pclim_procs_mod, only: cc1_pclim_known_sub, cc1_pclim_known_func
    implicit none
    type :: cc1_pclt_func_t
        procedure(cc1_pclt_func), pointer, nopass :: pf => null()
    end type
    type :: cc1_pclt_sub_t
        procedure(cc1_pclt_sub), pointer, nopass :: pf => null()
    end type
    type(cc1_pclt_sub_t) :: cc1_pclt_s1 = cc1_pclt_sub_t(cc1_pclim_known_func)  ! {Error} interface mismatch for procedure pointer component 'pf' in structure constructor
    template cc1_pclt_unused {t}
        deferred type :: t
    contains
        subroutine cc1_pclt_noop(x)
            type(t), intent(in) :: x
        end subroutine cc1_pclt_noop
    end template
    type(cc1_pclt_func_t) :: cc1_pclt_s2 = cc1_pclt_func_t(cc1_pclim_known_sub)  ! {Error} interface mismatch for procedure pointer component 'pf' in structure constructor
contains
    integer function cc1_pclt_func()
        cc1_pclt_func = 0
    end function cc1_pclt_func
    subroutine cc1_pclt_sub()
    end subroutine cc1_pclt_sub
end module cc1_proc_component_later_interface_template_mod

! A procedure given in a template to a procedure pointer component whose
! interface is a module procedure defined later in the host must match that
! interface, whether the template or the host declares the component.
module cc1_proc_component_template_host_interface_mod
    use cc1_pclim_procs_mod, only: cc1_pclim_known_sub, cc1_pclim_known_func
    implicit none
    type :: cc1_pcth_sub_t
        procedure(cc1_pcth_sub), pointer, nopass :: pf => null()
    end type
    template cc1_pcth_tmpl {t}
        deferred type :: t
        type :: cc1_pcth_func_t
            procedure(cc1_pcth_func), pointer, nopass :: pf => null()
        end type
        type :: cc1_pcth_never_t
            procedure(cc1_pcth_never), pointer, nopass :: pf => null()  ! {Error} Interface 'cc1_pcth_never' is referenced but not defined
        end type
        type(cc1_pcth_sub_t), parameter :: cc1_pcth_c1 = cc1_pcth_sub_t(cc1_pclim_known_func)  ! {Error} interface mismatch for procedure pointer component 'pf' in structure constructor
        type(cc1_pcth_func_t), parameter :: cc1_pcth_c2 = cc1_pcth_func_t(cc1_pclim_known_sub)  ! {Error} interface mismatch for procedure pointer component 'pf' in structure constructor
    contains
        subroutine cc1_pcth_noop(x)
            type(t), intent(in) :: x
        end subroutine cc1_pcth_noop
    end template
    template cc1_pcth_unused {t}
        deferred type :: t
    contains
        subroutine cc1_pcth_noop2(x)
            type(t), intent(in) :: x
        end subroutine cc1_pcth_noop2
    end template
contains
    integer function cc1_pcth_func()
        cc1_pcth_func = 0
    end function cc1_pcth_func
    subroutine cc1_pcth_sub()
    end subroutine cc1_pcth_sub
end module cc1_proc_component_template_host_interface_mod

! A procedure given to a procedure pointer component of a derived type
! declared in a procedure must match the interface that the component takes
! from the procedure of that name accessible there, defined later, whether
! the procedure is in a template or is internal to another procedure. An
! internal procedure hides the host's procedure of the same name.
module cc1_proc_component_local_type_mod
    use cc1_pclim_procs_mod, only: cc1_pclim_known_sub, cc1_pclim_known_func
    implicit none
    template cc1_pcll_tmpl {t}
        deferred type :: t
    contains
        subroutine cc1_pcll_tmpl_noop()
            type :: cc1_pcll_tmpl_t
                procedure(cc1_pcll_sub), pointer, nopass :: pf => null()
            end type
            type(cc1_pcll_tmpl_t), parameter :: cc1_pcll_c1 = cc1_pcll_tmpl_t(cc1_pclim_known_func)  ! {Error} interface mismatch for procedure pointer component 'pf' in structure constructor
        end subroutine cc1_pcll_tmpl_noop
    end template
contains
    subroutine cc1_pcll_outer()
    contains
        subroutine cc1_pcll_inner()
            type :: cc1_pcll_t
                procedure(cc1_pcll_sub), pointer, nopass :: pf => null()
            end type
            type :: cc1_pcll_never_t
                procedure(cc1_pcll_never), pointer, nopass :: pf => null()  ! {Error} Interface 'cc1_pcll_never' is referenced but not defined
            end type
            type(cc1_pcll_t), parameter :: cc1_pcll_c2 = cc1_pcll_t(cc1_pclim_known_func)  ! {Error} interface mismatch for procedure pointer component 'pf' in structure constructor
        end subroutine cc1_pcll_inner
    end subroutine cc1_pcll_outer
    subroutine cc1_pcll_shadow()
        type :: cc1_pcll_t
            procedure(cc1_pcll_func), pointer, nopass :: pf => null()
        end type
        type(cc1_pcll_t), parameter :: cc1_pcll_c3 = cc1_pcll_t(cc1_pclim_known_func)  ! {Error} interface mismatch for procedure pointer component 'pf' in structure constructor
    contains
        subroutine cc1_pcll_func()
        end subroutine cc1_pcll_func
    end subroutine cc1_pcll_shadow
    subroutine cc1_pcll_sub()
    end subroutine cc1_pcll_sub
    integer function cc1_pcll_func()
        cc1_pcll_func = 0
    end function cc1_pcll_func
end module cc1_proc_component_local_type_mod

! GNU GETCWD needs a definable scalar default character output and a definable
! scalar integer STATUS, and is impure. A user procedure named getcwd shadows it.
subroutine cc1_getcwd_subroutine_errors(cc1_gc_in)
    character(*), intent(in) :: cc1_gc_in
    character(100) :: cc1_gc_c, cc1_gc_arr(2)
    integer :: cc1_gc_i
    real :: cc1_gc_r
    call getcwd(cc1_gc_i)  ! {Error} getcwd requires a scalar default-kind character output variable
    call getcwd(cc1_gc_arr)  ! {Error} getcwd requires a scalar default-kind character output variable
    call getcwd('xxx')  ! {Error} getcwd requires a scalar default-kind character output variable
    call getcwd(cc1_gc_in)  ! {Error} getcwd requires a scalar default-kind character output variable
    call getcwd(cc1_gc_c, cc1_gc_r)  ! {Error} getcwd status must be a scalar integer output variable
    call getcwd(cc1_gc_c, 0)  ! {Error} getcwd status must be a scalar integer output variable
end subroutine cc1_getcwd_subroutine_errors

subroutine cc1_getcwd_function_errors(cc1_gc_in)
    character(*), intent(in) :: cc1_gc_in
    character(100) :: cc1_gc_arr(2)
    integer :: getcwd, cc1_gc_s
    intrinsic :: getcwd
    cc1_gc_s = getcwd(cc1_gc_s)  ! {Error} getcwd requires one scalar default-kind character output variable
    cc1_gc_s = getcwd(cc1_gc_arr)  ! {Error} getcwd requires one scalar default-kind character output variable
    cc1_gc_s = getcwd('xxx')  ! {Error} getcwd requires one scalar default-kind character output variable
    cc1_gc_s = getcwd(cc1_gc_in)  ! {Error} getcwd requires one scalar default-kind character output variable
end subroutine cc1_getcwd_function_errors

pure subroutine cc1_getcwd_pure_subroutine(cc1_gc_c)
    character(*), intent(out) :: cc1_gc_c
    call getcwd(cc1_gc_c)  ! {Error} Call to impure intrinsic subroutine is not allowed inside a PURE procedure
end subroutine cc1_getcwd_pure_subroutine

pure subroutine cc1_getcwd_pure_function(cc1_gc_c, cc1_gc_s)
    character(*), intent(out) :: cc1_gc_c
    integer, intent(out) :: cc1_gc_s
    integer :: getcwd
    intrinsic :: getcwd
    cc1_gc_s = getcwd(cc1_gc_c)  ! {Error} call to impure intrinsic getcwd is not allowed inside a PURE procedure
end subroutine cc1_getcwd_pure_function

subroutine cc1_getcwd_user_shadow()
    character(4) :: cc1_gc_c
    call getcwd(cc1_gc_c)
contains
    subroutine getcwd(c)
        character(*), intent(out) :: c
        c = 'okay'
    end subroutine getcwd
end subroutine cc1_getcwd_user_shadow

! GETCWD's argument keywords are C and STATUS; the function form takes only C.
subroutine cc1_getcwd_keyword_errors()
    character(100) :: cc1_gk_c
    integer :: getcwd, cc1_gk_s
    intrinsic :: getcwd
    call getcwd(cwd=cc1_gk_c)  ! {Error} Unrecognized keyword argument cwd passed to getcwd intrinsic.
    cc1_gk_s = getcwd(cwd=cc1_gk_c)  ! {Error} Unrecognized keyword argument cwd passed to getcwd intrinsic.
    cc1_gk_s = getcwd(cc1_gk_c, cc1_gk_s)  ! {Error} Incorrect number of arguments passed to the 'getcwd' intrinsic.
end subroutine cc1_getcwd_keyword_errors

! An elemental procedure without the IMPURE prefix is pure (Fortran 2018
! 15.8.1), so it cannot do output; an impure elemental one can.
elemental integer function cc1_elemental_print_error(n)
    implicit none
    integer, intent(in) :: n
    print *, n  ! {Error} PRINT statement is not allowed inside a PURE procedure
    cc1_elemental_print_error = n
end function cc1_elemental_print_error

impure elemental integer function cc1_impure_elemental_print(n)
    implicit none
    integer, intent(in) :: n
    print *, n
    cc1_impure_elemental_print = n
end function cc1_impure_elemental_print

! An array passed to a scalar dummy argument.
subroutine cc1_array_to_scalar_dummy()
    implicit none
    integer :: a(3)
    a = 1
    call cc1_scalar_dummy(a)  ! {Error} rank mismatch in argument `n`: the dummy argument is a scalar but the actual argument is an array of rank 1
contains
    subroutine cc1_scalar_dummy(n)
        integer, intent(in) :: n
        print *, n
    end subroutine
end subroutine

module cc1_procptr_later_init_a
contains
    integer function cc1_plia_int()
        cc1_plia_int = 42
    end function cc1_plia_int
    real function cc1_plia_real()
        cc1_plia_real = 0
    end function cc1_plia_real
end module cc1_procptr_later_init_a
module cc1_procptr_later_init_m
    use cc1_procptr_later_init_a
    procedure(cc1_plim_real), pointer :: cc1_plim_p1 => cc1_plia_int  ! {Error} type mismatch in initialization: `FunctionType(return_type: integer)` cannot be assigned to `FunctionType(return_type: real) pointer`
    procedure(cc1_plia_real), pointer :: cc1_plim_p2 => cc1_plim_int  ! {Error} type mismatch in initialization: `FunctionType(return_type: integer)` cannot be assigned to `FunctionType(return_type: real) pointer`
contains
    real function cc1_plim_real()
        cc1_plim_real = 0
    end function cc1_plim_real
    integer function cc1_plim_int()
        cc1_plim_int = 42
    end function cc1_plim_int
end module cc1_procptr_later_init_m
module cc1_procptr_undefined_iface_m
    procedure(cc1_puim_nosuch), pointer :: cc1_puim_q => cc1_puim_g  ! {Error} Interface 'cc1_puim_nosuch' is referenced but not defined
contains
    integer function cc1_puim_g()
        cc1_puim_g = 1
    end function cc1_puim_g
end module cc1_procptr_undefined_iface_m
module cc1_procptr_undefined_target_m
    procedure(cc1_putm_nosuch), pointer :: cc1_putm_a => null()  ! {Error} Interface 'cc1_putm_nosuch' is referenced but not defined
    procedure(cc1_putm_f), pointer :: cc1_putm_q => cc1_putm_nosuch
    type :: cc1_putm_t
        procedure(cc1_putm_f), pointer, nopass :: c => cc1_putm_nosuch
    end type cc1_putm_t
contains
    integer function cc1_putm_f()
        cc1_putm_f = 0
    end function cc1_putm_f
end module cc1_procptr_undefined_target_m
module cc1_procptr_later_nonproc_a
    interface cc1_plna_gen
        module procedure cc1_plna_g
    end interface cc1_plna_gen
contains
    real function cc1_plna_g()
        cc1_plna_g = 0
    end function cc1_plna_g
end module cc1_procptr_later_nonproc_a
module cc1_procptr_later_nonproc_m
    use cc1_procptr_later_nonproc_a
    integer :: cc1_plnm_x = 3
    procedure(cc1_plnm_f), pointer :: cc1_plnm_p1 => cc1_plnm_x  ! {Error} type mismatch in initialization: `integer` cannot be assigned to `FunctionType() pointer`
    procedure(cc1_plnm_f), pointer :: cc1_plnm_p2 => cc1_plnm_y  ! {Error} type mismatch in initialization: `integer` cannot be assigned to `FunctionType(return_type: integer) pointer`
    procedure(cc1_plnm_f), pointer :: cc1_plnm_p3 => cc1_plnm_gen  ! {Error} Symbol 'cc1_plnm_gen' must be a variable or a procedure
    procedure(cc1_plnm_f), pointer :: cc1_plnm_p4 => cc1_plna_gen  ! {Error} Symbol 'cc1_plna_gen' must be a variable or a procedure
    integer :: cc1_plnm_y = 4
    interface cc1_plnm_gen
        module procedure cc1_plnm_f
    end interface cc1_plnm_gen
contains
    integer function cc1_plnm_f()
        cc1_plnm_f = 0
    end function cc1_plnm_f
end module cc1_procptr_later_nonproc_m

! The elements that a DATA statement initializes must be inside the array and
! match the number of values.
subroutine cc1_data_section_errors(n)
    implicit none
    integer :: n, i
    integer :: cc1_ds_a(4), cc1_ds_b(4), cc1_ds_c(4), cc1_ds_d(4), cc1_ds_e(3)
    integer :: cc1_ds_s, cc1_ds_f(5)
    data cc1_ds_a(1) /1/
    data cc1_ds_a(3:5) /3, 4, 5/  ! {Error} Array index 5 is out of bounds (1 to 4) in dimension 1
    data cc1_ds_b(1:3) /1, 2/  ! {Error} DATA statement element count mismatch: 3 elements on left-hand side, 2 values on right-hand side
    data cc1_ds_c(1:2) /1, 2, 3/  ! {Error} DATA statement element count mismatch: 2 elements on left-hand side, 3 values on right-hand side
    data cc1_ds_d(2:3), cc1_ds_s /1, 2/  ! {Error} DATA statement element count mismatch: 3 elements on left-hand side, 2 values on right-hand side
    data cc1_ds_e(1:3), (cc1_ds_f(i), i=1,n) /1, 2/  ! {Error} DATA statement element count mismatch: more elements on left-hand side than 2 values on right-hand side
end subroutine cc1_data_section_errors

! A procedure pointer component of a named constant, or of a subobject of a
! named constant, is not a procedure component reference, whose base is a
! variable (C901, R1040): it can be neither a procedure pointer target nor an
! actual argument.
module cc1_proc_component_of_constant_mod
    use cc1_pclim_procs_mod, only: cc1_pclim_known_func
    implicit none
    type :: cc1_pcoc_t
        procedure(cc1_pclim_known_func), pointer, nopass :: f => null()
    end type
    type :: cc1_pcoc_outer_t
        type(cc1_pcoc_t) :: inner
    end type
    type(cc1_pcoc_t), parameter :: cc1_pcoc_c = cc1_pcoc_t(cc1_pclim_known_func)
    type(cc1_pcoc_outer_t), parameter :: cc1_pcoc_o = &
        cc1_pcoc_outer_t(cc1_pcoc_t(cc1_pclim_known_func))
    type(cc1_pcoc_t), parameter :: cc1_pcoc_cs(2) = cc1_pcoc_t(cc1_pclim_known_func)
contains
    subroutine cc1_pcoc_use()
        procedure(cc1_pclim_known_func), pointer :: q
        integer :: r
        q => cc1_pcoc_c%f  ! {Error} a procedure pointer component of a named constant cannot be a pointer assignment target
        q => cc1_pcoc_o%inner%f  ! {Error} a procedure pointer component of a named constant cannot be a pointer assignment target
        q => cc1_pcoc_cs(2)%f  ! {Error} a procedure pointer component of a named constant cannot be a pointer assignment target
        r = cc1_pcoc_call(cc1_pcoc_c%f)  ! {Error} a procedure pointer component of a named constant cannot be an actual argument
        call cc1_pcoc_take_pointer(cc1_pcoc_o%inner%f)  ! {Error} a procedure pointer component of a named constant cannot be an actual argument
    end subroutine cc1_pcoc_use
    integer function cc1_pcoc_call(g)
        procedure(cc1_pclim_known_func) :: g
        cc1_pcoc_call = g()
    end function cc1_pcoc_call
    subroutine cc1_pcoc_take_pointer(g)
        procedure(cc1_pclim_known_func), pointer, intent(in) :: g
    end subroutine cc1_pcoc_take_pointer
end module cc1_proc_component_of_constant_mod

! Nor can it be an argument of `associated` or a procedure pointer component
! value in a structure constructor (R758, C7109).
module cc1_proc_component_of_constant_2_mod
    use cc1_pclim_procs_mod, only: cc1_pclim_known_func
    use cc1_proc_component_of_constant_mod, only: cc1_pcoc_t, cc1_pcoc_c, &
        cc1_pcoc_o, cc1_pcoc_cs
    implicit none
    type :: cc1_pcoc2_t
        procedure(cc1_pclim_known_func), pointer, nopass :: f => null()
        procedure(cc1_pclim_known_func), pointer, nopass :: g => null()
    end type
contains
    subroutine cc1_pcoc2_use()
        procedure(cc1_pclim_known_func), pointer :: q
        type(cc1_pcoc_t) :: v
        type(cc1_pcoc2_t) :: w
        logical :: l
        q => cc1_pclim_known_func
        l = associated(q, cc1_pcoc_c%f)  ! {Error} a procedure pointer component of a named constant cannot be an argument of associated
        l = associated(q, cc1_pcoc_o%inner%f)  ! {Error} a procedure pointer component of a named constant cannot be an argument of associated
        l = associated(cc1_pcoc_cs(1)%f)  ! {Error} a procedure pointer component of a named constant cannot be an argument of associated
        v = cc1_pcoc_t(cc1_pcoc_c%f)  ! {Error} a procedure pointer component of a named constant cannot be a component value in a structure constructor
        v = cc1_pcoc_t(f=cc1_pcoc_o%inner%f)  ! {Error} a procedure pointer component of a named constant cannot be a component value in a structure constructor
        w = cc1_pcoc2_t(g=cc1_pcoc_cs(2)%f, &  ! {Error} a procedure pointer component of a named constant cannot be a component value in a structure constructor
            f=cc1_pclim_known_func)
    end subroutine cc1_pcoc2_use
end module cc1_proc_component_of_constant_2_mod

! A pointer component of a named constant cannot be a pointer object
! either: a named constant is not a variable (C901).
module cc1_proc_component_of_constant_3_mod
    use cc1_pclim_procs_mod, only: cc1_pclim_known_func
    use cc1_proc_component_of_constant_mod, only: cc1_pcoc_c, cc1_pcoc_cs
    implicit none
    type :: cc1_pcoc3_t
        integer, pointer :: p => null()
    end type
    type(cc1_pcoc3_t), parameter :: cc1_pcoc3_c = cc1_pcoc3_t(null())
contains
    subroutine cc1_pcoc3_use()
        procedure(cc1_pclim_known_func), pointer :: q
        integer, target :: x
        q => cc1_pclim_known_func
        cc1_pcoc_c%f => q  ! {Error} Cannot assign to a constant variable
        cc1_pcoc_cs(1)%f => null()  ! {Error} Cannot assign to a constant variable
        nullify(cc1_pcoc_c%f)  ! {Error} Cannot assign to a constant variable
        cc1_pcoc3_c%p => x  ! {Error} Cannot assign to a constant variable
        nullify(cc1_pcoc3_c%p)  ! {Error} Cannot assign to a constant variable
    end subroutine cc1_pcoc3_use
end module cc1_proc_component_of_constant_3_mod

module cc1_proc_component_of_constant_4_procs_mod
    implicit none
contains
    integer function cc1_pcoc4_twice(x)
        integer, intent(in) :: x
        cc1_pcoc4_twice = 2*x
    end function cc1_pcoc4_twice
end module cc1_proc_component_of_constant_4_procs_mod

! Nor can it be called (R1520, R1521, R1522), or be an initial procedure
! target, which is a procedure name (R1518).
module cc1_proc_component_of_constant_4_mod
    use cc1_pclim_procs_mod, only: cc1_pclim_known_sub, cc1_pclim_known_func
    use cc1_proc_component_of_constant_mod, only: cc1_pcoc_c, cc1_pcoc_cs
    use cc1_proc_component_of_constant_4_procs_mod, only: cc1_pcoc4_twice
    implicit none
    type :: cc1_pcoc4_t
        procedure(cc1_pclim_known_sub), pointer, nopass :: sp => null()
        procedure(cc1_pcoc4_twice), pointer, nopass :: f => null()
        integer :: n = 0
    end type
    type :: cc1_pcoc4_outer_t
        type(cc1_pcoc4_t) :: inner
    end type
    type(cc1_pcoc4_t), parameter :: cc1_pcoc4_c = &
        cc1_pcoc4_t(cc1_pclim_known_sub, cc1_pcoc4_twice, 3)
    type(cc1_pcoc4_outer_t), parameter :: cc1_pcoc4_o = &
        cc1_pcoc4_outer_t(cc1_pcoc4_t(cc1_pclim_known_sub, cc1_pcoc4_twice, 4))
    type(cc1_pcoc4_t), parameter :: cc1_pcoc4_table(2) = &
        cc1_pcoc4_t(cc1_pclim_known_sub, cc1_pcoc4_twice, 1)
    type :: cc1_pcoc4_holder_t
        procedure(cc1_pclim_known_func), pointer, nopass :: g => cc1_pcoc_cs(1)%f  ! {Error} a procedure pointer component of a named constant cannot be an initial procedure target
    end type
    procedure(cc1_pclim_known_func), pointer :: cc1_pcoc4_q => cc1_pcoc_c%f  ! {Error} a procedure pointer component of a named constant cannot be an initial procedure target
contains
    subroutine cc1_pcoc4_use()
        integer :: r
        call cc1_pcoc4_c%sp()  ! {Error} a procedure pointer component of a named constant cannot be called
        call cc1_pcoc4_o%inner%sp()  ! {Error} a procedure pointer component of a named constant cannot be called
        call cc1_pcoc4_table(2)%sp()  ! {Error} a procedure pointer component of a named constant cannot be called
        r = cc1_pcoc4_c%f(1)  ! {Error} a procedure pointer component of a named constant cannot be called
        r = cc1_pcoc4_c%f(cc1_pcoc4_c%n)  ! {Error} a procedure pointer component of a named constant cannot be called
        r = 1 + cc1_pcoc4_o%inner%f(cc1_pcoc4_table(1)%f(2))  ! {Error} a procedure pointer component of a named constant cannot be called (twice)
        r = cc1_pcoc4_take_pointer(cc1_pcoc4_table(1)%f)  ! {Error} a procedure pointer component of a named constant cannot be an actual argument
    end subroutine cc1_pcoc4_use
    integer function cc1_pcoc4_take_pointer(g)
        procedure(cc1_pcoc4_twice), pointer, intent(in) :: g
        cc1_pcoc4_take_pointer = 0
    end function cc1_pcoc4_take_pointer
end module cc1_proc_component_of_constant_4_mod

! The interface of a dummy procedure or procedure pointer result shall not
! depend on its own characteristics (Fortran 2023 15.4.3.6), directly or
! through the interfaces of other dummy procedures or results.
module cc1_cyclic_procedure_interfaces
implicit none
contains
    subroutine cc1_cpi_a(g)
        procedure(cc1_cpi_b) :: g
    end subroutine cc1_cpi_a

    subroutine cc1_cpi_b(k)
        procedure(cc1_cpi_a) :: k  ! {Error} interface 'cc1_cpi_a' of dummy procedure 'k' depends on the characteristics of 'k'
    end subroutine cc1_cpi_b

    subroutine cc1_cpi_self(g)
        procedure(cc1_cpi_self) :: g  ! {Error} interface 'cc1_cpi_self' of dummy procedure 'g' depends on the characteristics of 'g'
    end subroutine cc1_cpi_self

    function cc1_cpi_result_a() result(r)
        procedure(cc1_cpi_result_b), pointer :: r
        r => null()
    end function cc1_cpi_result_a

    function cc1_cpi_result_b() result(r)
        procedure(cc1_cpi_result_a), pointer :: r  ! {Error} interface 'cc1_cpi_result_a' of procedure pointer result 'r' depends on the characteristics of 'r'
        r => null()
    end function cc1_cpi_result_b

    function cc1_cpi_result_self() result(r)
        procedure(cc1_cpi_result_self), pointer :: r  ! {Error} interface 'cc1_cpi_result_self' of procedure pointer result 'r' depends on the characteristics of 'r'
        r => null()
    end function cc1_cpi_result_self
end module cc1_cyclic_procedure_interfaces

! Later uses of procedures with an interface that depends on its own
! characteristics are checked after the interface is reported.
module cc1_cyclic_procedure_interface_uses
use cc1_cyclic_procedure_interfaces, only: cc1_cpi_a, cc1_cpi_result_a
implicit none
type :: cc1_cpu_holder
    procedure(cc1_cpu_f), pointer, nopass :: pf => null()
end type cc1_cpu_holder
interface cc1_cpu_generic
    procedure cc1_cpu_f
end interface cc1_cpu_generic
contains
    subroutine cc1_cpu_f(g)
        procedure(cc1_cpu_h) :: g
        procedure(cc1_cpu_h), pointer :: q
        q => g
    end subroutine cc1_cpu_f

    subroutine cc1_cpu_h(k)
        procedure(cc1_cpu_f) :: k  ! {Error} interface 'cc1_cpu_f' of dummy procedure 'k' depends on the characteristics of 'k'
    end subroutine cc1_cpu_h

    integer function cc1_cpu_fn_f(g)
        procedure(cc1_cpu_fn_h) :: g
        cc1_cpu_fn_f = 1
    end function cc1_cpu_fn_f

    integer function cc1_cpu_fn_h(k)
        procedure(cc1_cpu_fn_f) :: k  ! {Error} interface 'cc1_cpu_fn_f' of dummy procedure 'k' depends on the characteristics of 'k'
        cc1_cpu_fn_h = k() + 1
    end function cc1_cpu_fn_h

    subroutine cc1_cpu_uses()
        procedure(cc1_cpu_f), pointer :: pp
        procedure(cc1_cpi_a), pointer :: pa
        procedure(cc1_cpi_result_a), pointer :: pr
        type(cc1_cpu_holder) :: p
        integer :: i
        pp => cc1_cpu_f
        p%pf => cc1_cpu_f
        pa => cc1_cpi_a
        pr => cc1_cpi_result_a
        call cc1_cpu_generic(cc1_cpu_h)
        i = "x"  ! {Error} Type mismatch in assignment, the types must be compatible
    end subroutine cc1_cpu_uses
end module cc1_cyclic_procedure_interface_uses

! A function whose interface depends on its own characteristics keeps its
! result after the error: a result with argument-dependent array bounds or
! character length becomes allocatable with deferred bounds and length.
module cc1_cyclic_interface_results
implicit none
type :: cc1_cir_t
    integer :: i
end type cc1_cir_t
contains
    function cc1_cir_chr_f(g, n) result(r)
        procedure(cc1_cir_chr_h) :: g
        integer, intent(in) :: n
        character(len=n) :: r
        r = "x"
    end function cc1_cir_chr_f

    function cc1_cir_chr_h(k, n) result(r)
        procedure(cc1_cir_chr_f) :: k  ! {Error} interface 'cc1_cir_chr_f' of dummy procedure 'k' depends on the characteristics of 'k'
        integer, intent(in) :: n
        character(len=n) :: r
        r = k()
    end function cc1_cir_chr_h

    function cc1_cir_chr_arr_f(g, n) result(r)
        procedure(cc1_cir_chr_arr_h) :: g
        integer, intent(in) :: n
        character(len=n) :: r(n)
        r = "x"
    end function cc1_cir_chr_arr_f

    function cc1_cir_chr_arr_h(k, n) result(r)
        procedure(cc1_cir_chr_arr_f) :: k  ! {Error} interface 'cc1_cir_chr_arr_f' of dummy procedure 'k' depends on the characteristics of 'k'
        integer, intent(in) :: n
        character(len=n) :: r(n)
        r = k()
    end function cc1_cir_chr_arr_h

    function cc1_cir_arr_f(g, n) result(r)
        procedure(cc1_cir_arr_h) :: g
        integer, intent(in) :: n
        integer :: r(n)
        r = 1
    end function cc1_cir_arr_f

    integer function cc1_cir_arr_h(k, n) result(r)
        procedure(cc1_cir_arr_f) :: k  ! {Error} interface 'cc1_cir_arr_f' of dummy procedure 'k' depends on the characteristics of 'k'
        integer, intent(in) :: n
        r = sum(k())
    end function cc1_cir_arr_h

    function cc1_cir_dt_f(g) result(r)
        procedure(cc1_cir_dt_h) :: g
        type(cc1_cir_t) :: r
        r%i = 1
    end function cc1_cir_dt_f

    function cc1_cir_dt_h(k) result(r)
        procedure(cc1_cir_dt_f) :: k  ! {Error} interface 'cc1_cir_dt_f' of dummy procedure 'k' depends on the characteristics of 'k'
        type(cc1_cir_t) :: r
        r = k()
    end function cc1_cir_dt_h

    subroutine cc1_cir_Case(g)
        procedure(CC1_CIR_CASE) :: g  ! {Error} interface 'cc1_cir_case' of dummy procedure 'g' depends on the characteristics of 'g'
    end subroutine cc1_cir_Case

    subroutine cc1_cir_later()
        integer :: i
        i = "x"  ! {Error} Type mismatch in assignment, the types must be compatible
    end subroutine cc1_cir_later
end module cc1_cyclic_interface_results

! A procedure whose interface has no result is not a function, even when the
! interface is unknown after an error.
module cc1_resultless_interface_references
implicit none
contains
    subroutine cc1_rir_sub()
    end subroutine cc1_rir_sub

    integer function cc1_rir_call(k)
        procedure(cc1_rir_sub) :: k
        cc1_rir_call = k()  ! {Error} procedure 'k' is referenced as a function, but its interface has no result
    end function cc1_rir_call

    function cc1_rir_local_f(g) result(r)
        procedure(cc1_rir_local_h) :: g
        type :: cc1_rir_local_t
            integer :: i
        end type cc1_rir_local_t
        type(cc1_rir_local_t) :: r
        r%i = 1
    end function cc1_rir_local_f

    integer function cc1_rir_local_h(k)
        procedure(cc1_rir_local_f) :: k  ! {Error} interface 'cc1_rir_local_f' of dummy procedure 'k' depends on the characteristics of 'k'
        print *, k()  ! {Error} procedure 'k' is referenced as a function, but its interface has no result
        cc1_rir_local_h = 1
    end function cc1_rir_local_h
end module cc1_resultless_interface_references

! Procedure pointers and procedure pointer components with a subroutine
! interface are reported by their source names.
module cc1_resultless_pointer_references
implicit none
type :: cc1_rpr_t
    procedure(cc1_rpr_sub), pointer, nopass :: pf => null()
end type cc1_rpr_t
contains
    subroutine cc1_rpr_sub()
    end subroutine cc1_rpr_sub

    subroutine cc1_rpr_use()
        procedure(cc1_rpr_sub), pointer :: p
        type(cc1_rpr_t) :: o
        real :: x
        p => cc1_rpr_sub
        o%pf => cc1_rpr_sub
        x = p()  ! {Error} procedure 'p' is referenced as a function, but its interface has no result
        x = o%pf()  ! {Error} procedure 'pf' is referenced as a function, but its interface has no result
    end subroutine cc1_rpr_use
end module cc1_resultless_pointer_references

! A required dummy procedure must not be omitted in a call.
module missing_proc_arg_mod
    implicit none
contains
    subroutine take_proc(x, get_ptr)
        integer, intent(out) :: x
        interface
            subroutine get_ptr(ptr)
                integer, intent(out) :: ptr
            end subroutine get_ptr
        end interface
        call get_ptr(x)
    end subroutine
end module

subroutine missing_proc_arg_caller()
    use missing_proc_arg_mod
    implicit none
    integer :: x
    call take_proc(x)
end subroutine

! A procedure given to a procedure pointer component in a structure
! constructor must have the characteristics of the component's explicit
! interface (Fortran 2018 7.5.10, 10.2.2.4), also a module procedure defined
! later.
module cc1_proc_component_interface_mod
    implicit none
    abstract interface
        subroutine cc1_pci_sub_iface(i)
            integer, intent(in) :: i
        end subroutine cc1_pci_sub_iface
        integer function cc1_pci_func_iface(i)
            integer, intent(in) :: i
        end function cc1_pci_func_iface
    end interface
    type :: cc1_pci_t
        procedure(cc1_pci_sub_iface), pointer, nopass :: p => null()
        procedure(cc1_pci_func_iface), pointer, nopass :: f => null()
    end type
    type(cc1_pci_t), parameter :: cc1_pci_c = cc1_pci_t(cc1_pci_noarg)  ! {Error} interface mismatch for procedure pointer component 'p' in structure constructor
    type(cc1_pci_t) :: cc1_pci_s = cc1_pci_t(f=cc1_pci_real_func)  ! {Error} interface mismatch for procedure pointer component 'f' in structure constructor
contains
    subroutine cc1_pci_noarg()
    end subroutine cc1_pci_noarg
    subroutine cc1_pci_real_arg(r)
        real, intent(in) :: r
    end subroutine cc1_pci_real_arg
    subroutine cc1_pci_int8_arg(i)
        integer(8), intent(in) :: i
    end subroutine cc1_pci_int8_arg
    integer function cc1_pci_int_func(i)
        integer, intent(in) :: i
        cc1_pci_int_func = i
    end function cc1_pci_int_func
    real function cc1_pci_real_func(i)
        integer, intent(in) :: i
        cc1_pci_real_func = i
    end function cc1_pci_real_func
    subroutine cc1_pci_use()
        type(cc1_pci_t) :: x
        type(cc1_pci_t) :: y = cc1_pci_t(cc1_pci_noarg)  ! {Error} interface mismatch for procedure pointer component 'p' in structure constructor
        procedure(cc1_pci_func_iface), pointer :: q
        x = cc1_pci_t(cc1_pci_noarg)  ! {Error} interface mismatch for procedure pointer component 'p' in structure constructor
        x = cc1_pci_t(cc1_pci_real_arg)  ! {Error} interface mismatch for procedure pointer component 'p' in structure constructor
        x = cc1_pci_t(cc1_pci_int8_arg)  ! {Error} interface mismatch for procedure pointer component 'p' in structure constructor
        x = cc1_pci_t(p=cc1_pci_int_func)  ! {Error} interface mismatch for procedure pointer component 'p' in structure constructor
        q => cc1_pci_int_func
        x = cc1_pci_t(f=cc1_pci_real_func)  ! {Error} interface mismatch for procedure pointer component 'f' in structure constructor
        x = cc1_pci_t(q)  ! {Error} interface mismatch for procedure pointer component 'p' in structure constructor
        x = cc1_pci_t(f=q)
    end subroutine cc1_pci_use
end module cc1_proc_component_interface_mod

! Derived types with identical components are still distinct types, so a
! procedure taking one does not match an interface taking the other.
module cc1_proc_component_dt_dummy_mod
    implicit none
    type :: cc1_pcd_a_t
        integer :: i
    end type
    type :: cc1_pcd_b_t
        integer :: i
    end type
    abstract interface
        subroutine cc1_pcd_iface(x)
            import :: cc1_pcd_a_t
            type(cc1_pcd_a_t), intent(in) :: x
        end subroutine cc1_pcd_iface
    end interface
    type :: cc1_pcd_t
        procedure(cc1_pcd_iface), pointer, nopass :: p => null()
    end type
contains
    subroutine cc1_pcd_b_arg(x)
        type(cc1_pcd_b_t), intent(in) :: x
    end subroutine cc1_pcd_b_arg
    subroutine cc1_pcd_use()
        type(cc1_pcd_t) :: x
        x = cc1_pcd_t(cc1_pcd_b_arg)  ! {Error} interface mismatch for procedure pointer component 'p' in structure constructor
    end subroutine cc1_pcd_use
end module cc1_proc_component_dt_dummy_mod

! The legacy PAUSE stop code must be a scalar integer or default character.
module cc1_pause_codes
implicit none
contains
    subroutine cc1_pause_use()
        integer :: codes(2)
        codes = 1
        pause 3.0  ! {Error} `pause` code must be a scalar integer or default character expression, found real(4)
        pause codes  ! {Error} `pause` code must be a scalar integer or default character expression, found integer(4) array
    end subroutine cc1_pause_use
end module cc1_pause_codes

module cc1_bindc_character_length
    implicit none
    character(len=5), bind(c) :: s  ! {Error} bind(c) variable `s` must have character length one
    character(len=5), bind(c) :: a(3)  ! {Error} bind(c) variable `a` must have character length one
end module cc1_bindc_character_length

function cc1_bindc_implicit_result() bind(c)
    character(len=5) :: cc1_bindc_implicit_result  ! {Error} character function result `cc1_bindc_implicit_result` must have constant length one in a BIND(C) procedure
end function

function cc1_bindc_explicit_result() result(c) bind(c)
    character(len=5) :: c  ! {Error} character function result `c` must have constant length one in a BIND(C) procedure
end function

! Unsupported complex*N and logical*N kinds get no style suggestion,
! only the semantic error.
module cc1_complex_star
implicit none
    complex*64 :: cc1_cs_z64  ! {Error} Kind 32 is not supported for Complex
    complex*24 :: cc1_cs_z24  ! {Error} Kind 12 is not supported for Complex
    complex*7 :: cc1_cs_z7  ! {Error} Kind 3 is not supported for Complex
    logical*3 :: cc1_cs_l3  ! {Error} Kind 3 is not supported for Logical
end module cc1_complex_star

! FILE= is required when STATUS is NEW or REPLACE. Omitted STATUS, OLD,
! UNKNOWN, and SCRATCH do not require it; SCRATCH forbids FILE=.
subroutine cc1_open_status_new_replace_no_file()
    character(len=7) :: cc1_open_status
    open(1, status='new')  ! {Error} open with status 'new' requires a file specifier
    open(2, status='replace')  ! {Error} open with status 'replace' requires a file specifier
    open(3, status='NEW')  ! {Error} open with status 'NEW' requires a file specifier
    open(4, status='REPLACE')  ! {Error} open with status 'REPLACE' requires a file specifier
    open(5, file='cc1_open_new.dat', status='new')
    open(6, file='cc1_open_replace.dat', status='replace')
    open(7, status='scratch')
    open(8, status='old')
    open(9, status='unknown')
    open(10)
    cc1_open_status = 'new'
    open(11, status=cc1_open_status)
end subroutine cc1_open_status_new_replace_no_file

! An array element passed to an assumed-shape dummy is never sequence
! associated, so the error does not suggest --legacy-array-sections.
module cc1_element_assumed_shape
implicit none
contains
    subroutine cc1_eas_dummy(x)
        integer, intent(in) :: x(:)
    end subroutine cc1_eas_dummy
    subroutine cc1_eas_use()
        integer :: c(5)
        c = 1
        call cc1_eas_dummy(c(2))  ! {Error} Passing a scalar argument to an array dummy argument is not allowed
    end subroutine cc1_eas_use
end module cc1_element_assumed_shape

! An element of a pointer array may not be contiguous with the elements that
! follow it, so it is never sequence associated with an array dummy.
module cc1_element_pointer_array
implicit none
contains
    subroutine cc1_epa_dummy(x)
        integer, intent(inout) :: x(2,2)
    end subroutine cc1_epa_dummy
    subroutine cc1_epa_use()
        integer, pointer :: p(:,:)
        allocate(p(2,3))
        call cc1_epa_dummy(p(2,1))  ! {Error} Passing an element of a pointer array to an array dummy argument is not allowed
    end subroutine cc1_epa_use
end module cc1_element_pointer_array

! An external procedure is not accessible by host association, so a name used
! as a variable in another scoping unit is not the external procedure.
subroutine cc1_external_name_sub()
end subroutine cc1_external_name_sub

real function cc1_external_name_fn()
    cc1_external_name_fn = 1.0
end function cc1_external_name_fn

subroutine cc1_external_name_user()
    cc1_external_name_sub = 1.0  ! {Error} Variable 'cc1_external_name_sub' is not declared
    print *, cc1_external_name_fn  ! {Error} Variable 'cc1_external_name_fn' is not declared
end subroutine cc1_external_name_user

! Reading into the real or imaginary part of a complex array with a vector
! subscript is not supported yet; other complex parts can be read.
module cc1_read_complex_part
implicit none
contains
    subroutine cc1_rcp_use()
        complex :: z, w(3)
        character(len=20) :: s
        s = '1 2 3'
        read(s, *) z%re, w(1:3:2)%im
        read(s, *) w([1, 3])%im  ! {Error} reading into the real or imaginary part of a complex array with a vector subscript is not supported yet
    end subroutine cc1_rcp_use
end module cc1_read_complex_part

! A subobject of a named constant is a constant, not a variable, so it cannot
! be an actual argument for an INTENT(OUT) or INTENT(INOUT) dummy.
module cc1_named_constant_subobject
implicit none
type :: cc1_ncs_t
    integer :: k
    integer :: a(2)
end type cc1_ncs_t
type(cc1_ncs_t), parameter :: cc1_ncs_s = cc1_ncs_t(7, [8, 9])
type(cc1_ncs_t), parameter :: cc1_ncs_p(2) = &
    [cc1_ncs_t(5, [1, 2]), cc1_ncs_t(6, [3, 4])]
character(len=4), parameter :: cc1_ncs_c(2) = ["abcd", "efgh"]
contains
    subroutine cc1_ncs_int(n)
        integer, intent(inout) :: n
        n = 1
    end subroutine cc1_ncs_int
    subroutine cc1_ncs_arr(n)
        integer, intent(out) :: n(:)
        n = 1
    end subroutine cc1_ncs_arr
    subroutine cc1_ncs_chr(n)
        character(len=*), intent(inout) :: n
        n = "z"
    end subroutine cc1_ncs_chr
    subroutine cc1_ncs_use(i)
        integer, intent(in) :: i
        call cc1_ncs_int(cc1_ncs_s%k)  ! {Error} Non-variable expression in variable definition context
        call cc1_ncs_int(cc1_ncs_p(1)%a(2))  ! {Error} Non-variable expression in variable definition context
        call cc1_ncs_int(cc1_ncs_p(i)%k)  ! {Error} Non-variable expression in variable definition context
        call cc1_ncs_arr(cc1_ncs_s%a)  ! {Error} Non-variable expression in variable definition context
        call cc1_ncs_arr(cc1_ncs_p(1)%a(1:2))  ! {Error} Non-variable expression in variable definition context
        call cc1_ncs_chr(cc1_ncs_c(1)(1:2))  ! {Error} Non-variable expression in variable definition context
    end subroutine cc1_ncs_use
end module cc1_named_constant_subobject

! A parenthesized null() is not allowed in an initializer either.
subroutine cc1_paren_null_initializer_integer()
    implicit none
    integer :: i = (null())  ! {Error} null() cannot initialize 'i' of type integer(4), which is neither a pointer nor allocatable
end subroutine cc1_paren_null_initializer_integer

subroutine cc1_paren_null_initializer_type()
    implicit none
    type :: cc1_pni_t
        integer :: v = 1
    end type
    type(cc1_pni_t) :: x = (null())  ! {Error} null() cannot initialize 'x' of type type(cc1_pni_t), which is neither a pointer nor allocatable
end subroutine cc1_paren_null_initializer_type

! A parenthesized equivalence object is an expression, not a variable.
subroutine cc1_paren_equivalence_element()
    implicit none
    real :: a(3), b
    equivalence ((a(2)), b)  ! {Error} an equivalence object must be a variable, an array element or a substring
end subroutine cc1_paren_equivalence_element

subroutine cc1_paren_equivalence_name()
    implicit none
    real :: a(3), b
    equivalence (b, (a))  ! {Error} an equivalence object must be a variable, an array element or a substring
end subroutine cc1_paren_equivalence_name

module cc1_pointer_bounds
contains
    subroutine cc1_pointer_bounds_use()
        integer, target :: a(6), b(2, 3)
        integer, pointer :: p(:), q(:, :)
        p(:) => a  ! {Error} every lower bound must be present in a pointer bounds specification or remapping list
        q(1:, 1:2) => b  ! {Error} either all or none of the upper bounds must be present in a pointer bounds remapping list
        q(1:, 1:) => a  ! {Error} the rank of the pointer and of the data target must agree in a pointer bounds specification
    end subroutine cc1_pointer_bounds_use
end module cc1_pointer_bounds
module cc1_pointer_bounds_null
contains
    subroutine cc1_pointer_bounds_null_use()
        real, pointer :: arr(:)
        arr(1:2) => null()  ! {Error} the data target of a pointer bounds remapping list cannot be null()
    end subroutine cc1_pointer_bounds_null_use
end module cc1_pointer_bounds_null
module cc1_pointer_remapping_target
contains
    subroutine cc1_pointer_remapping_target_use(x)
        integer, target :: x(:, :)
        integer, target :: a(4, 5), s
        integer, pointer :: p(:), q(:, :)
        q(1:2, 1:3) => a(1:4:2, 1:3)  ! {Error} the data target of a pointer bounds remapping list must have rank one or be simply contiguous
        p(1:3) => s  ! {Error} the data target of a pointer bounds remapping list must have rank one or be simply contiguous
        p(1:4) => x  ! {Error} the data target of a pointer bounds remapping list must have rank one or be simply contiguous
    end subroutine cc1_pointer_remapping_target_use
end module cc1_pointer_remapping_target
module cc1_pointer_bounds_stride
contains
    subroutine cc1_pointer_bounds_stride_use()
        integer, target :: a(10)
        integer, pointer :: p(:)
        p(1:5:2) => a  ! {Error} a stride cannot appear in a pointer bounds specification or remapping list
        p(1::2) => a  ! {Error} a stride cannot appear in a pointer bounds specification or remapping list
    end subroutine cc1_pointer_bounds_stride_use
end module cc1_pointer_bounds_stride
module cc1_pointer_bounds_type
contains
    subroutine cc1_pointer_bounds_type_use()
        real, target :: a(6)
        real, pointer :: p(:)
        real :: r
        integer :: v(1)
        integer(2) :: v2(1)
        character(len=1) :: ch
        logical(1) :: l1
        p(1.5:) => a  ! {Error} a bound in a pointer bounds specification or remapping list must be of type integer, found real(4)
        p(r:4) => a  ! {Error} a bound in a pointer bounds specification or remapping list must be of type integer, found real(4)
        p(1:r) => a  ! {Error} a bound in a pointer bounds specification or remapping list must be of type integer, found real(4)
        p(v:) => a  ! {Error} a bound in a pointer bounds specification or remapping list must be scalar
        p(ch:) => a  ! {Error} a bound in a pointer bounds specification or remapping list must be of type integer, found string
        p(v2:) => a  ! {Error} a bound in a pointer bounds specification or remapping list must be scalar
        p(r:5_8) => a  ! {Error} a bound in a pointer bounds specification or remapping list must be of type integer, found real(4)
        p(v:5_8) => a  ! {Error} a bound in a pointer bounds specification or remapping list must be scalar
        p(l1:) => a  ! {Error} a bound in a pointer bounds specification or remapping list must be of type integer, found logical(1)
    end subroutine cc1_pointer_bounds_type_use
end module cc1_pointer_bounds_type
module cc1_subscript_type
contains
    subroutine cc1_subscript_type_use()
        integer :: a(5), b(2, 3), v(1)
        real :: r
        character(len=1) :: ch
        logical :: l
        print *, a(ch:)  ! {Error} an array subscript must be of type integer, found string
        print *, a(ch)  ! {Error} an array subscript must be of type integer, found string
        print *, a(r:)  ! {Error} an array subscript must be of type integer, found real(4)
        print *, a(1:4:r)  ! {Error} an array subscript must be of type integer, found real(4)
        print *, b(1, l:3)  ! {Error} an array subscript must be of type integer, found logical(4)
        print *, a(v:)  ! {Error} a bound or stride of a subscript triplet must be scalar
        print *, ch(r:1)  ! {Error} a substring index must be of type integer, found real(4)
    end subroutine cc1_subscript_type_use
end module cc1_subscript_type
module cc1_pointer_bounds_boz
contains
    subroutine cc1_pointer_bounds_boz_use()
        integer, target :: a(6), b(2, 3)
        integer, pointer :: p(:), q(:, :)
        p(z'3':) => a  ! {Error} a bound in a pointer bounds specification or remapping list must be of type integer, found a BOZ literal constant
        q(z'2':, 1:) => b  ! {Error} a bound in a pointer bounds specification or remapping list must be of type integer, found a BOZ literal constant
    end subroutine cc1_pointer_bounds_boz_use
end module cc1_pointer_bounds_boz

! C1588: an intent(out) dummy argument of a pure procedure shall not be
! polymorphic or have a polymorphic allocatable ultimate component.
module cc1_pure_poly_intent_out
    implicit none
    type :: cc1_ppo_t
        integer :: i
    end type
    type :: cc1_ppo_w
        class(cc1_ppo_t), allocatable :: c
    end type
    type :: cc1_ppo_w2
        type(cc1_ppo_w) :: inner
    end type
    abstract interface
        pure subroutine cc1_ppo_iface(a)
            import :: cc1_ppo_t
            class(cc1_ppo_t), intent(out) :: a  ! {Error} intent(out) dummy argument 'a' of pure procedure 'cc1_ppo_iface' cannot be polymorphic
        end subroutine
    end interface
contains
    pure subroutine cc1_ppo_class(a)
        class(cc1_ppo_t), intent(out) :: a  ! {Error} intent(out) dummy argument 'a' of pure procedure 'cc1_ppo_class' cannot be polymorphic
        a%i = 1
    end subroutine
    pure subroutine cc1_ppo_class_alloc(a)
        class(cc1_ppo_t), allocatable, intent(out) :: a  ! {Error} intent(out) dummy argument 'a' of pure procedure 'cc1_ppo_class_alloc' cannot be polymorphic
    end subroutine
    pure subroutine cc1_ppo_star(a)
        class(*), intent(out) :: a(:)  ! {Error} intent(out) dummy argument 'a' of pure procedure 'cc1_ppo_star' cannot be polymorphic
    end subroutine
    elemental subroutine cc1_ppo_elemental(a)
        class(cc1_ppo_t), intent(out) :: a  ! {Error} intent(out) dummy argument 'a' of pure procedure 'cc1_ppo_elemental' cannot be polymorphic
        a%i = 1
    end subroutine
    pure integer function cc1_ppo_func(a)
        class(cc1_ppo_t), pointer, intent(out) :: a  ! {Error} intent(out) dummy argument 'a' of pure procedure 'cc1_ppo_func' cannot be polymorphic
        cc1_ppo_func = 1
    end function
    pure subroutine cc1_ppo_comp(a)
        type(cc1_ppo_w), intent(out) :: a  ! {Error} intent(out) dummy argument 'a' of pure procedure 'cc1_ppo_comp' cannot have a polymorphic allocatable ultimate component
    end subroutine
    pure subroutine cc1_ppo_nested_comp(a)
        type(cc1_ppo_w2), intent(out) :: a  ! {Error} intent(out) dummy argument 'a' of pure procedure 'cc1_ppo_nested_comp' cannot have a polymorphic allocatable ultimate component
    end subroutine
    subroutine cc1_ppo_host()
        type(cc1_ppo_t) :: x
        call cc1_ppo_internal(x)
    contains
        pure subroutine cc1_ppo_internal(a)
            class(cc1_ppo_t), intent(out) :: a  ! {Error} intent(out) dummy argument 'a' of pure procedure 'cc1_ppo_internal' cannot be polymorphic
            a%i = 1
        end subroutine
    end subroutine
end module cc1_pure_poly_intent_out

! An output implied-do loop with values of different types, some of them of
! derived type, that cannot be wrapped into a per-iteration struct is not
! supported yet with run-time bounds or step, with a nested loop that reuses
! the variable of an enclosing loop, with more than 256 iterations of bounds
! that are not all literals, with >1000 values, or in an unformatted transfer.
subroutine implied_do_mixed_derived_types_error(n)
    implicit none
    type :: cc1_idl_a
        integer :: i = 1
    end type
    type :: cc1_idl_b
        integer :: j = 2
    end type
    integer, intent(in) :: n
    integer, parameter :: m = 300
    type(cc1_idl_a) :: x(3)
    type(cc1_idl_b) :: y(3)
    class(cc1_idl_a), allocatable :: c(:); integer :: i, j, k(3)
    character(80) :: line
    k = 3
    print '(*(i0,1x))', (x(i), y(i), i=1,n)
    print *, (x(i), y(i), i=1,3,n)
    print '(*(i0,1x))', (c, y(1), i=1,n)  ! {Error} run-time bounds or step is not supported yet
    print '(*(i0,1x))', ((x(1), i=1,2), y(1), i=1,3)  ! not conforming, but accepted: the nested loop has a variable of its own
    print '(*(i0,1x))', (c, y(1), i=1,m)  ! {Error} more than 256 iterations, bounds that are not all literals ... is not supported yet
    write(10) (x(i), y(i), i=1,3)  ! {Error} unformatted output of an implied-do loop ... is not supported yet
    print '(*(i0,1x))', (x(i), y(i), i=1,3)
    print '(*(i0,1x))', (x(i), (y(j), j=1,2), i=1,3)
    print '(*(i0,1x))', ((x(i), j=1,1), y(i), i=1,3)
    print '(*(i0,1x))', (x(i), (y(j), j=1,i), i=1,3)
    write(line, '(*(i0,1x))') (k(i), x(i), i=1,n)
    print '(*(i0,1x))', (c, y(1), i=1,501)  ! {Error} more than 1000 values ... is not supported yet
    print '(*(i0,1x))', (x(1), y(1), i=1,500)
    print '(*(i0,1x))', (x(1), k(1), i=1,501)
    print *, (x(i), (y(j), j=1,n), i=1,0)
end subroutine implied_do_mixed_derived_types_error

! Defined output of the elements of a polymorphic array, as an array item or
! as the items of an implied-do loop, is not supported yet.
module cc1_dtio_poly_array_1
    implicit none
    type :: cc1_dtio_t
        integer :: v = 3
    contains
        procedure :: cc1_dtio_wf
        generic :: write(formatted) => cc1_dtio_wf
    end type
contains
    subroutine cc1_dtio_wf(dtv, unit, iotype, v_list, iostat, iomsg)
        class(cc1_dtio_t), intent(in) :: dtv
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        write(unit, '(a,i0)', iostat=iostat) 'T', dtv%v
    end subroutine

    subroutine cc1_dtio_poly_array_error()
        class(cc1_dtio_t), allocatable :: c(:)
        integer :: i
        allocate(c(2))
        print '(2(dt,1x))', c  ! {Error} defined output of the elements of a polymorphic array is not supported yet
        print '(2(dt,1x))', (c(i), i = 1, 2)  ! {Error} defined output of the elements of a polymorphic array is not supported yet
    end subroutine
end module

module cc1_dc_index_name
contains
    subroutine cc1_dc_index_assign(r)
        integer, intent(out) :: r(3)
        integer :: i
        do concurrent (i = 1:3)
            do i = 1, 2
                i = 5  ! {Error} Assignment to loop variable `i` is not allowed
            end do
            r(i) = 1
        end do
    end subroutine
end module cc1_dc_index_name

module cc1_matmul_overflow
contains
    subroutine cc1_matmul_overflow_sub()
        integer, parameter :: a(1,1) = reshape([100000], [1,1])
        integer, parameter :: x(1) = [100000]
        integer(1), parameter :: b(1,2) = reshape([100_1, 100_1], [1,2])
        integer(1), parameter :: v(2) = [1_1, 1_1]
        integer(8), parameter :: c(1,2) = reshape([9223372036854775807_8, 1_8], [1,2])
        integer(8), parameter :: u(2) = [1_8, 1_8]
        integer, parameter :: p(1) = matmul(a, x)  ! {Error} integer overflow in `matmul`
        integer :: y(1)
        integer(1) :: w(1)
        integer(8) :: z(1)
        y = matmul(a, x)  ! {Error} integer overflow in `matmul`
        w = matmul(b, v)  ! {Error} integer overflow in `matmul`
        z = matmul(c, u)  ! {Error} integer overflow in `matmul`
    end subroutine
end module cc1_matmul_overflow

module cc1_section_scalar_subscript_shape
contains
    subroutine cc1_section_scalar_subscript_shape_sub()
        real :: a(2,5), b(4,2,5)
        b = 1.0
        a = b(2,:,1:3)  ! {Error} Different shape for array assignment on dimension 2(5 and 3)
    end subroutine
end module cc1_section_scalar_subscript_shape

module cc1_deallocate_stat
contains
    subroutine cc1_deallocate_stat_sub()
        integer, allocatable :: a(:)
        real :: r
        integer :: s(2)
        allocate(a(2))
        deallocate(a, stat=r)  ! {Error} `stat` argument of `deallocate` must be a scalar of type integer
        deallocate(a, stat=s)  ! {Error} `stat` argument of `deallocate` must be a scalar of type integer
        deallocate(a, errmsg=r)  ! {Error} `errmsg` argument of `deallocate` must be a scalar of type character
    end subroutine
end module cc1_deallocate_stat

module cc1_assumed_rank_intrinsic_argument
contains
    subroutine cc1_assumed_rank_sum(x)
        integer, intent(in) :: x(..)
        print *, sum(x)  ! {Error} assumed-rank arguments are not supported for intrinsic `sum`
    end subroutine

    subroutine cc1_assumed_rank_maxval(x)
        integer, intent(in) :: x(..)
        print *, maxval(x)  ! {Error} assumed-rank arguments are not supported for intrinsic `maxval`
    end subroutine
end module cc1_assumed_rank_intrinsic_argument

module cc1_size_assumed_size
contains
    subroutine cc1_size_assumed_size_sub(n, c, d)
        integer, intent(in) :: n
        real, intent(in) :: c(n,*), d(*)
        print *, size(c)  ! {Error} size of an assumed-size array requires the DIM argument
        print *, size(c, 2)  ! {Error} the extent of the last dimension of an assumed-size array is not defined
        print *, size(d, dim=1)  ! {Error} the extent of the last dimension of an assumed-size array is not defined
    end subroutine
end module cc1_size_assumed_size

module cc1_size_assumed_size_bindc
contains
    subroutine cc1_size_assumed_size_bindc_sub(n, c, d) bind(c)
        use iso_c_binding, only: c_int, c_float
        integer(c_int), value :: n
        real(c_float), intent(in) :: c(n,*), d(*)
        print *, size(c)  ! {Error} size of an assumed-size array requires the DIM argument
        print *, size(c, 2)  ! {Error} the extent of the last dimension of an assumed-size array is not defined
        print *, size(d, 1)  ! {Error} the extent of the last dimension of an assumed-size array is not defined
    end subroutine
end module cc1_size_assumed_size_bindc

module cc1_cyclic_iface_a
contains
    subroutine cc1_cyclic_iface_call(a)
        real :: a(2)
        call cc1_cyclic_iface_ext(a)  ! {Error} referencing the external procedure 'cc1_cyclic_iface_ext' in the module 'cc1_cyclic_iface_a' without an explicit interface is not supported yet when its interface names an entity of the module 'cc1_cyclic_iface_b', which uses 'cc1_cyclic_iface_a'
    end subroutine
end module cc1_cyclic_iface_a

module cc1_cyclic_iface_b
    use cc1_cyclic_iface_a
    integer :: m = 2
end module cc1_cyclic_iface_b

subroutine cc1_cyclic_iface_ext(a)
    use cc1_cyclic_iface_b, only: m
    real :: a(m)
    a = 0
end subroutine

module cc1_file_fn_iface_m
contains
    subroutine cc1_file_fn_iface_call(a)
        real :: a(6)
        call cc1_file_fn_iface_ext(a, 3)  ! {Error} referencing the external procedure 'cc1_file_fn_iface_ext' in the module 'cc1_file_fn_iface_m' without an explicit interface is not supported yet when its interface calls the procedure 'cc1_file_fn_iface_len', which has an implicit interface
    end subroutine
end module cc1_file_fn_iface_m

integer function cc1_file_fn_iface_len(n)
    integer, intent(in) :: n
    cc1_file_fn_iface_len = 2*n
end function

subroutine cc1_file_fn_iface_ext(a, n)
    integer, intent(in) :: n
    real :: a(cc1_file_fn_iface_len(n))
    a = 0
end subroutine

subroutine selected_real_kind_empty()
    print *, selected_real_kind()  ! {Error} selected_real_kind requires at least one of p, r or radix
end subroutine

subroutine selected_real_kind_empty_parameter()
    integer, parameter :: k = selected_real_kind()  ! {Error} selected_real_kind requires at least one of p, r or radix
end subroutine

module cc1_volatile_no_entities
contains
    subroutine cc1_volatile_no_entities_sub(x)
        integer :: x
        volatile  ! {Error} the volatile statement requires a list of entities
        x = 1
    end subroutine
end module cc1_volatile_no_entities

module cc1_asynchronous_no_entities
contains
    subroutine cc1_asynchronous_no_entities_sub(x)
        integer :: x
        asynchronous  ! {Error} the asynchronous statement requires a list of entities
        x = 1
    end subroutine
end module cc1_asynchronous_no_entities

module cc1_character_spec_function
contains
    pure function half(s) result(t)
        character(*), intent(in) :: s
        character(len(s)/2) :: t
        t = s
    end function
    pure integer function length_value()
        length_value = 5
    end function
end module

module cc1_nonconstant_character_length
    use cc1_character_spec_function
    character(*), parameter :: text = 'abcdeedcba'
    character(len(half(text))) :: inquiry  ! {Error} character length must be a constant expression in this context
    character(1 + len(half(text))) :: composite  ! {Error} character length must be a constant expression in this context
    character :: old*(len(half(text)))  ! {Error} character length must be a constant expression in this context
    character(1) :: overridden*(len(half(text)))  ! {Error} character length must be a constant expression in this context
    character(length_value()) :: direct  ! {Error} character length must be a constant expression in this context
end module

block data cc1_nonconstant_character_block_data
    use cc1_character_spec_function
    character(len(half('abcdeedcba'))) :: t  ! {Error} character length must be a constant expression in this context
    common /cc1_character_common/ t  ! {Error} Variable 't' is not declared
end block data

module cc1_generic_character_length
    interface generic_length
        pure integer function cc1_length_value()
        end function
    end interface
    character(generic_length()) :: t  ! {Error} character length must be a constant expression in this context
end module

module cc1_inquire_delim
contains
    subroutine cc1_inquire_delim_sub(input)
        character(*), intent(in) :: input
        character(20) :: delim
        character(20) :: delim_array(2)
        character(kind=4, len=20) :: wide_delim
        character(*), parameter :: fixed = 'NONE'
        integer :: number
        inquire(6, delim=trim(delim))  ! {Error} delim in inquire must be a definable variable
        inquire(6, delim='NONE')  ! {Error} delim in inquire must be a definable variable
        inquire(6, delim=fixed)  ! {Error} delim in inquire must be a definable variable
        inquire(6, delim=fixed(1:2))  ! {Error} delim in inquire must be a definable variable
        inquire(6, delim=input)  ! {Error} delim in inquire must be a definable variable
        inquire(6, delim=input(1:2))  ! {Error} delim in inquire must be a definable variable
        inquire(6, delim=number)  ! {Error} delim in inquire must be a scalar character(kind=1) variable
        inquire(6, delim=delim_array)  ! {Error} delim in inquire must be a scalar character(kind=1) variable
        inquire(6, delim=wide_delim)  ! {Error} delim in inquire must be a scalar character(kind=1) variable
        inquire(6, delim=(delim))  ! {Error} delim in inquire must be a definable variable
    end subroutine
end module cc1_inquire_delim

module cc1_pure_associated_data
    type :: item
        integer :: value
    end type
    integer :: scalar, cc1_pa_values(3)
    type(item) :: object
end module

module cc1_pure_associated_assignment
contains
    pure integer function host_result() result(res)
        call inner()
    contains
        pure subroutine inner()
            res = 10  ! {Error} cannot assign to host-associated variable 'res' in a pure procedure
        end subroutine
    end function

    subroutine host_objects()
        use cc1_pure_associated_data, only: item
        integer :: scalar, cc1_pa_values(3)
        type(item) :: object
        character(3) :: text
    contains
        pure subroutine inner()
            scalar = 1  ! {Error} cannot assign to host-associated variable 'scalar' in a pure procedure
            object%value = 2  ! {Error} cannot assign to host-associated variable 'object' in a pure procedure
            cc1_pa_values(1) = 3  ! {Error} cannot assign to host-associated variable 'cc1_pa_values' in a pure procedure
            cc1_pa_values(2:3) = 4  ! {Error} cannot assign to host-associated variable 'cc1_pa_values' in a pure procedure
            text(1:2) = 'ab'  ! {Error} cannot assign to host-associated variable 'text' in a pure procedure
            block
                scalar = 5  ! {Error} cannot assign to host-associated variable 'scalar' in a pure procedure
            end block
        end subroutine
    end subroutine

    pure subroutine use_objects()
        use cc1_pure_associated_data, only: renamed => scalar, object, cc1_pa_values
        renamed = 1  ! {Error} cannot assign to use-associated variable 'scalar' in a pure procedure
        object%value = 2  ! {Error} cannot assign to use-associated variable 'object' in a pure procedure
        cc1_pa_values(1:2) = 3  ! {Error} cannot assign to use-associated variable 'cc1_pa_values' in a pure procedure
    end subroutine
end module

module cc1_logical_reduce
contains
    subroutine cc1_logical_reduce_sub()
        integer :: i, k
        real :: r
        logical :: l
        k = 7
        r = 1.0
        l = .true.
        do concurrent (i = 1:4) reduce(.and.: k)  ! {Error} reduction variable 'k' for operator .and. must be of type logical, found integer(4)
            k = iand(k, 7)
        end do
        do concurrent (i = 1:4) reduce(.or.: r)  ! {Error} reduction variable 'r' for operator .or. must be of type logical, found real(4)
            r = r + 1.0
        end do
        do concurrent (i = 1:4) reduce(.eqv.: l, k)  ! {Error} reduction variable 'k' for operator .eqv. must be of type logical, found integer(4)
            l = l .eqv. .true.
        end do
        do concurrent (i = 1:4) reduce(.neqv.: k)  ! {Error} reduction variable 'k' for operator .neqv. must be of type logical, found integer(4)
            k = k + 1
        end do
    end subroutine
end module

module cc1_branch_into_construct
contains
    subroutine cc1_branch_into_construct_sub()
        integer :: i, k
        k = 0
        go to 20  ! {Error} branch to label 20 enters a DO loop from outside it
        do i = 1, 3
20          k = k + 1
        end do
        go to 30  ! {Error} branch to label 30 enters a BLOCK construct from outside it
        block
            integer :: m
30          m = k
            k = m + 1
        end block
    end subroutine
end module

module cc1_ibset_pos
    integer(1), parameter :: lower_ok = ibset(0_1, 0), upper_ok = ibset(0_1, 7)
    integer(8), parameter :: widest_ok = ibset(0_8, 63_8)
    integer(1), parameter :: above8 = ibset(0_1, 8)  ! {Error} `pos` argument of `ibset` intrinsic must be less than bit_size(i)
    integer(2), parameter :: above16 = ibset(0_2, 16)  ! {Error} `pos` argument of `ibset` intrinsic must be less than bit_size(i)
    integer(4), parameter :: above32 = ibset(0_4, 32)  ! {Error} `pos` argument of `ibset` intrinsic must be less than bit_size(i)
    integer(8), parameter :: above64 = ibset(0_8, 64_8)  ! {Error} `pos` argument of `ibset` intrinsic must be less than bit_size(i)
    integer(8), parameter :: large_pos = ibset(0_8, 9223372036854775807_8)  ! {Error} `pos` argument of `ibset` intrinsic must be less than bit_size(i)
    integer(1), parameter :: negative = ibset(0_1, -1)  ! {Error} `pos` argument of `ibset` intrinsic must be non-negative
    integer(8), parameter :: lowest_pos = ibset(0_8, -9223372036854775807_8 - 1_8)  ! {Error} `pos` argument of `ibset` intrinsic must be non-negative
end module

! A nonintrinsic elemental procedure cannot be a procedure pointer target
! (Fortran 2018 C1031), nor an initial procedure target (C1519) (#16573).
module cc1_elemental_proc_target
implicit none
abstract interface
    integer function cc1_ept_iface(x)
        integer, intent(in) :: x
    end function
end interface
type cc1_ept_t
    procedure(cc1_ept_iface), pointer, nopass :: c => null()
end type
procedure(cc1_ept_iface), pointer :: cc1_ept_later => cc1_ept_ef  ! {Error} nonintrinsic elemental procedure 'cc1_ept_ef' cannot be a procedure pointer target
contains
elemental integer function cc1_ept_ef(x)
    integer, intent(in) :: x
    cc1_ept_ef = x + 1
end function
subroutine cc1_ept_sub()
    type cc1_ept_u
        procedure(cc1_ept_iface), pointer, nopass :: c => cc1_ept_ef  ! {Error} nonintrinsic elemental procedure 'cc1_ept_ef' cannot be a procedure pointer target
    end type
    procedure(cc1_ept_iface), pointer :: p
    procedure(cc1_ept_iface), pointer :: q => cc1_ept_ef  ! {Error} nonintrinsic elemental procedure 'cc1_ept_ef' cannot be a procedure pointer target
    type(cc1_ept_t) :: a
    p => cc1_ept_ef  ! {Error} nonintrinsic elemental procedure 'cc1_ept_ef' cannot be a procedure pointer target
    a%c => cc1_ept_ef  ! {Error} nonintrinsic elemental procedure 'cc1_ept_ef' cannot be a procedure pointer target
    a = cc1_ept_t(cc1_ept_ef)  ! {Error} nonintrinsic elemental procedure 'cc1_ept_ef' cannot be a procedure pointer target
end subroutine
end module

module cc1_procptr_component_nopass
    type :: t_implicit_procptr
        procedure(), pointer :: s  ! {Error} procedure pointer component 's' with an implicit interface must have the NOPASS attribute
    end type
    type :: t_typed_procptr
        procedure(integer), pointer :: f  ! {Error} procedure pointer component 'f' with an implicit interface must have the NOPASS attribute
    end type
    type :: t_kinded_procptr
        procedure(real(8)), pointer :: g  ! {Error} procedure pointer component 'g' with an implicit interface must have the NOPASS attribute
    end type
end module

module cc1_duplicate_implicit_none
    implicit none
    implicit none  ! {Error} duplicate implicit none statement
contains
    subroutine cc1_duplicate_implicit_none_sub()
        implicit none
        implicit none (external)  ! {Error} duplicate implicit none statement
    end subroutine
    integer function cc1_duplicate_implicit_none_fn()
        implicit none (type)
        implicit none  ! {Error} duplicate implicit none statement
        cc1_duplicate_implicit_none_fn = 1
    end function
end module

module cc1_elemental_allocatable_dummy
contains
    elemental integer function cc1_ead_f(x)
        integer, allocatable, intent(in) :: x  ! {Error} dummy argument 'x' of elemental procedure 'cc1_ead_f' cannot be allocatable
        cc1_ead_f = 1
    end function
    elemental subroutine cc1_ead_s(y)
        integer, allocatable, intent(inout) :: y  ! {Error} dummy argument 'y' of elemental procedure 'cc1_ead_s' cannot be allocatable
    end subroutine
end module

module cc1_shifta_out_of_range
contains
    subroutine cc1_shifta_sub(n)
        integer, intent(in) :: n
        print *, shifta(n, 33)  ! {Error} shift argument of shifta out of range
        print *, shifta(n, -1_8)  ! {Error} shift argument of shifta out of range
        print *, shifta(n, [1, 40])  ! {Error} shift argument of shifta out of range
    end subroutine
end module

module cc1_private_binding_def
    type :: cc1_pb_t
    contains
        procedure, private, nopass :: cc1_pb_s
        procedure, private, nopass :: cc1_pb_f
    end type
    type :: cc1_pb_default_t
    contains
        private
        procedure, nopass :: cc1_pb_s
        procedure, public, nopass :: cc1_pb_f
    end type
contains
    subroutine cc1_pb_s()
    end subroutine
    integer function cc1_pb_f()
        cc1_pb_f = 1
    end function
end module

module cc1_private_binding_use
    use cc1_private_binding_def
contains
    subroutine cc1_pb_use()
        type(cc1_pb_t) :: x
        type(cc1_pb_default_t) :: y
        integer :: k
        call x%cc1_pb_s()  ! {Error} type-bound procedure 'cc1_pb_s' of derived type 'cc1_pb_t' is private and cannot be accessed outside module 'cc1_private_binding_def'
        k = x%cc1_pb_f()  ! {Error} type-bound procedure 'cc1_pb_f' of derived type 'cc1_pb_t' is private and cannot be accessed outside module 'cc1_private_binding_def'
        call y%cc1_pb_s()  ! {Error} type-bound procedure 'cc1_pb_s' of derived type 'cc1_pb_default_t' is private and cannot be accessed outside module 'cc1_private_binding_def'
        k = y%cc1_pb_f()
    end subroutine
end module

module cc1_private_generic_def
    type :: cc1_pg_t
    contains
        procedure, nopass :: cc1_pg_s
        generic, private :: cc1_pg_gen => cc1_pg_s
    end type
    type :: cc1_pg_default_t
    contains
        private
        procedure, public, nopass :: cc1_pg_s
        generic :: cc1_pg_gen => cc1_pg_s
        generic, public :: cc1_pg_pub => cc1_pg_s
    end type
contains
    subroutine cc1_pg_s()
    end subroutine
end module

module cc1_private_generic_use
    use cc1_private_generic_def
contains
    subroutine cc1_pg_use()
        type(cc1_pg_t) :: x
        type(cc1_pg_default_t) :: y
        call x%cc1_pg_gen()  ! {Error} generic type-bound procedure 'cc1_pg_gen' of derived type 'cc1_pg_t' is private and cannot be accessed outside module 'cc1_private_generic_def'
        call y%cc1_pg_gen()  ! {Error} generic type-bound procedure 'cc1_pg_gen' of derived type 'cc1_pg_default_t' is private and cannot be accessed outside module 'cc1_private_generic_def'
        call y%cc1_pg_pub()
        call x%cc1_pg_s()
    end subroutine
end module

module cc1_private_inherited_def
    type :: cc1_pi_t
    contains
        procedure, nopass :: cc1_pi_p
        generic, private :: cc1_pi_g => cc1_pi_p
        procedure, private, nopass :: cc1_pi_q
        generic :: cc1_pi_h => cc1_pi_q
    end type
contains
    integer function cc1_pi_p()
        cc1_pi_p = 1
    end function
    integer function cc1_pi_q()
        cc1_pi_q = 2
    end function
end module

module cc1_private_inherited_ext
    use cc1_private_inherited_def
    type, extends(cc1_pi_t) :: cc1_pi_c
    end type
contains
    subroutine cc1_pi_use()
        type(cc1_pi_c) :: y
        integer :: k
        k = y%cc1_pi_g()  ! {Error} generic type-bound procedure 'cc1_pi_g' of derived type 'cc1_pi_t' is private and cannot be accessed outside module 'cc1_private_inherited_def'
        k = y%cc1_pi_q()  ! {Error} type-bound procedure 'cc1_pi_q' of derived type 'cc1_pi_t' is private and cannot be accessed outside module 'cc1_private_inherited_def'
        k = y%cc1_pi_h()
        k = y%cc1_pi_p()
    end subroutine
end module

module cc1_private_inherited_use
    use cc1_private_inherited_ext
contains
    subroutine cc1_pi_use2()
        type(cc1_pi_c) :: y
        integer :: k
        k = y%cc1_pi_q()  ! {Error} type-bound procedure 'cc1_pi_q' of derived type 'cc1_pi_t' is private and cannot be accessed outside module 'cc1_private_inherited_def'
    end subroutine
end module

module cc_elem_dummies_m
    implicit none
    abstract interface
        pure integer function cc_elem_dummies_iface(i)
            integer, intent(in) :: i
        end function
    end interface
contains
    elemental integer function cc_elem_dummies_array(x)
        integer, intent(in) :: x(3)
        cc_elem_dummies_array = 1
    end function

    elemental subroutine cc_elem_dummies_pointer(x)
        integer, pointer, intent(in) :: x
    end subroutine

    elemental subroutine cc_elem_dummies_coarray(x)
        integer, intent(in) :: x[*]
    end subroutine

    elemental subroutine cc_elem_dummies_procedure(g, h)
        interface
            pure integer function g(i)
                integer, intent(in) :: i
            end function
        end interface
        procedure(cc_elem_dummies_iface), pointer, intent(in) :: h
    end subroutine

    elemental subroutine cc_elem_dummies_alt_return(x, *)
        integer, intent(in) :: x
    end subroutine
end module

module cc_elem_result_m
    implicit none
contains
    elemental function cc_elem_result_array(x) result(r)
        integer, intent(in) :: x
        integer :: r(2)
        r = x
    end function

    elemental function cc_elem_result_allocatable(x) result(r)
        integer, intent(in) :: x
        integer, allocatable :: r
        r = x
    end function

    elemental function cc_elem_result_pointer(x) result(r)
        integer, intent(in) :: x
        integer, pointer :: r
        r => null()
    end function

    elemental function cc_elem_result_len_trim(x) result(r)
        character(len=*), intent(in) :: x
        character(len=len_trim(x)) :: r
        r = x
    end function
end module

module cc_elem_pure_m
    implicit none

    type :: ccep_t
        integer :: h = 0
    end type

    interface
        pure integer function ccep_iface_fn(a)
            integer :: a
        end function
        pure subroutine ccep_iface_sub(b)
            integer :: b
        end subroutine
    end interface

contains

    elemental subroutine ccep_elem_sub(x)
        integer :: x
        x = 1
    end subroutine

    impure elemental subroutine ccep_impure_elem_sub(x)
        integer :: x
        x = 1
    end subroutine

    elemental integer function ccep_elem_fn(x, y)
        integer :: x
        integer, value :: y
        ccep_elem_fn = x + y
    end function

    elemental integer function ccep_elem_fn_out(x)
        integer, intent(out) :: x
        x = 1
        ccep_elem_fn_out = 1
    end function

    pure integer function ccep_pure_fn(a, b, p, v, g)
        integer, intent(out) :: a
        integer, intent(inout) :: b
        integer, pointer :: p
        integer, value :: v
        interface
            pure integer function g(y)
                integer, intent(in) :: y
            end function
        end interface
        a = 1
        ccep_pure_fn = b + p + v + g(1)
    end function

    pure subroutine ccep_pure_sub(x, p)
        integer :: x
        integer, pointer :: p
        x = p
    end subroutine

    pure integer function ccep_init() result(r)
        integer, parameter :: k = 3
        integer :: s = 9
        r = s + k
    end function

    elemental integer function ccep_init_type(x) result(r)
        integer, intent(in) :: x
        type(ccep_t) :: s = ccep_t(9)
        type(ccep_t) :: u
        r = s%h + u%h + x
    end function

    pure integer function ccep_save() result(r)
        integer, save :: s
        s = 1
        r = s
    end function
end module

module cc1_section_extent_one_int8
contains
    subroutine cc1_seo_sub(k)
        integer(8), intent(in) :: k
        integer :: z(10), y(3)
        z = 1
        y = z(k+1:k+1)  ! {Error} Different shape for array assignment on dimension 1(3 and 1)
    end subroutine
end module

module cc1_inquire_size_pos
contains
    subroutine cc1_inquire_size_pos_sub()
        real :: real_size, real_pos
        real(8) :: real8_size
        integer(8) :: pos_array(2)
        inquire(unit=10, size=real_size)  ! {Error} size in inquire must be a scalar integer variable
        inquire(unit=10, pos=real_pos)  ! {Error} pos in inquire must be a scalar integer variable
        inquire(unit=10, size=real8_size)  ! {Error} size in inquire must be a scalar integer variable
        inquire(unit=10, pos=pos_array)  ! {Error} pos in inquire must be a scalar integer variable
    end subroutine
end module cc1_inquire_size_pos

module cc1_inquire_nondefinable
    integer, parameter :: cc1_inquire_fixed = 1
contains
    subroutine cc1_inquire_nondefinable_sub(input)
        integer, intent(in) :: input
        inquire(unit=10, size=input)  ! {Error} size in inquire must be a scalar integer variable
        inquire(unit=10, pos=input)  ! {Error} pos in inquire must be a scalar integer variable
    end subroutine

    subroutine cc1_inquire_param_sub()
        inquire(unit=10, size=cc1_inquire_fixed)  ! {Error} size in inquire must be a scalar integer variable
    end subroutine
end module cc1_inquire_nondefinable

module cc_elem_calls_m
    implicit none
    abstract interface
        integer function cc_elem_calls_iface(x)
            integer, intent(in) :: x
        end function
        real function cc_elem_calls_riface(x)
            real, intent(in) :: x
        end function
    end interface
    type :: cc_elem_calls_t
        integer :: k = 0
    contains
        procedure, nopass :: get => cc_elem_calls_call_f
    end type
    interface assignment(=)
        module procedure cc_elem_calls_copy
    end interface
contains
    elemental integer function cc_elem_calls_ef(x)
        integer, intent(in) :: x
        cc_elem_calls_ef = x + 1
    end function

    elemental subroutine cc_elem_calls_es(x)
        integer, intent(inout) :: x
        x = x + 1
    end subroutine

    elemental subroutine cc_elem_calls_copy(to, from)
        type(cc_elem_calls_t), intent(out) :: to
        type(cc_elem_calls_t), intent(in) :: from
        to%k = from%k
    end subroutine

    integer function cc_elem_calls_call_f(f)
        procedure(cc_elem_calls_iface) :: f
        cc_elem_calls_call_f = f(1)
    end function

    real function cc_elem_calls_call_r(f)
        procedure(cc_elem_calls_riface) :: f
        cc_elem_calls_call_r = f(0.0)
    end function

    subroutine cc_elem_calls_call_s(s)
        interface
            subroutine s(x)
                integer, intent(inout) :: x
            end subroutine
        end interface
        integer :: i
        i = 1
        call s(i)
    end subroutine

    integer function cc_elem_calls_apply(h, x)
        interface
            elemental integer function h(x)
                integer, intent(in) :: x
            end function
        end interface
        integer, intent(in) :: x
        cc_elem_calls_apply = h(x)
    end function

    subroutine cc_elem_calls_use()
        intrinsic :: sin
        type(cc_elem_calls_t) :: o, a(2), c(3)
        integer :: b(3)
        b = [1, 2, 3]
        print *, cc_elem_calls_call_r(sin)
        print *, cc_elem_calls_call_f(cc_elem_calls_ef)
        print *, o%get(cc_elem_calls_ef)
        call cc_elem_calls_call_s(cc_elem_calls_es)
        call cc_elem_calls_es(b([3, 1]))
        call cc_elem_calls_es(b([1, 1]))
        c([2, 2]) = a
    end subroutine
end module

elemental subroutine cc_elem_calls_ext(x)
    integer, intent(inout) :: x
    x = x + 1
end subroutine

subroutine cc_elem_calls_implicit()
    integer :: b(3)
    b = [1, 2, 3]
    call cc_elem_calls_ext(b)
end subroutine

! A structure constructor in an initialization expression cannot give an
! allocatable component a value, since the constructor cannot allocate it in a
! constant initialization. The same constructor is valid in an assignment.
module cc1_allocatable_component_init
    implicit none
    type :: cc1_alloc_component_t
        integer, allocatable :: a(:)
    end type
    type(cc1_alloc_component_t) :: cc1_alloc_component_v = cc1_alloc_component_t([1, 2])  ! {Error} an initialization expression cannot specify a value for allocatable component 'a' of a structure constructor
end module

module cc1_polymorphic_c_ptr_intrinsics
    use, intrinsic :: iso_c_binding, only: c_ptr, c_loc, c_f_pointer
    implicit none

    type :: cc1_poly_t
        integer :: i
    end type
contains
    subroutine cc1_polymorphic_c_loc(x)
        class(*), target, intent(inout) :: x
        type(c_ptr) :: c
        c = c_loc(x)  ! {Error} the X argument of c_loc() shall not be polymorphic
    end subroutine

    subroutine cc1_polymorphic_c_loc_class_t(x)
        class(cc1_poly_t), target, intent(inout) :: x
        type(c_ptr) :: c
        c = c_loc(x)  ! {Error} the X argument of c_loc() shall not be polymorphic
    end subroutine

    subroutine cc1_polymorphic_c_f_pointer(p, q)
        type(c_ptr), intent(in) :: p
        class(*), pointer, intent(out) :: q
        call c_f_pointer(p, q)  ! {Error} the fptr argument of c_f_pointer() shall not be polymorphic
    end subroutine

    subroutine cc1_polymorphic_c_f_pointer_class_t(p, q)
        type(c_ptr), intent(in) :: p
        class(cc1_poly_t), pointer, intent(out) :: q
        call c_f_pointer(p, q)  ! {Error} the fptr argument of c_f_pointer() shall not be polymorphic
    end subroutine
end module

! A pointer, intent(in) dummy cannot have its association changed, so it
! cannot be passed to a pointer, intent(inout) dummy. Passing it to a
! non-pointer intent(inout) dummy, which modifies only the target, is valid.
module cc1_pointer_intent_in_actual
    implicit none
contains
    subroutine cc1_ptr_inout(x)
        integer, pointer, intent(inout) :: x
        nullify(x)
    end subroutine

    subroutine cc1_nonptr_inout(x)
        integer, intent(inout) :: x
        x = x + 1
    end subroutine

    subroutine cc1_ptr_intent_in(p)
        integer, pointer, intent(in) :: p
        call cc1_nonptr_inout(p)
        call cc1_ptr_inout(p)  ! {Error} Argument `p` with intent(in) passed to a dummy argument with modifying intent
    end subroutine
end module

! A char-length in the entity declaration overrides the type-spec length, but
! the overridden len= selector must still be a valid character length.
subroutine cc1_char_len_entity_override()
    implicit none
    character(len=cc1_char_len_nundef) :: c*4  ! {Error} Variable 'cc1_char_len_nundef' is not declared
end subroutine

! The specific procedures of a generic shall be distinguishable (C1514).
module cc1_ambiguous_generic
    implicit none
    type :: cc1_circle
    end type
    type, extends(cc1_circle) :: cc1_ellipse
    end type
    type :: cc1_visitor
    contains
        procedure :: cc1_visit_circle
        procedure :: cc1_visit_ellipse  ! {Error} ambiguous interfaces in generic 'visit' for 'cc1_visit_circle' and 'cc1_visit_ellipse'
        generic :: visit => cc1_visit_circle, cc1_visit_ellipse
    end type

    interface cc1_amb_names
        module procedure cc1_amb_x, cc1_amb_y  ! {Error} ambiguous interfaces in generic 'cc1_amb_names' for 'cc1_amb_x' and 'cc1_amb_y'
    end interface

    interface cc1_amb_optional
        subroutine cc1_amb_n(n)
            integer, intent(in) :: n
        end subroutine
        subroutine cc1_amb_nr(k, r)  ! {Error} ambiguous interfaces in generic 'cc1_amb_optional' for 'cc1_amb_n' and 'cc1_amb_nr'
            integer, intent(in) :: k
            real, intent(in), optional :: r
        end subroutine
    end interface

    ! Only the errors in the declarations: the dummy arguments are dropped.
    interface cc1_amb_after_error
        module procedure cc1_amb_err_a, cc1_amb_err_b
    end interface
contains
    subroutine cc1_amb_err_a(x)
        type(cc1_undefined_a) :: x  ! {Error} Derived type `cc1_undefined_a` is not defined
    end subroutine

    subroutine cc1_amb_err_b(x)
        type(cc1_undefined_b) :: x  ! {Error} Derived type `cc1_undefined_b` is not defined
    end subroutine

    subroutine cc1_visit_circle(v, c)
        class(cc1_visitor), intent(in) :: v
        class(cc1_circle), intent(in) :: c
    end subroutine

    subroutine cc1_visit_ellipse(v, e)
        class(cc1_visitor), intent(in) :: v
        class(cc1_ellipse), intent(in) :: e
    end subroutine

    subroutine cc1_amb_x(x)
        real(8) :: x
    end subroutine

    subroutine cc1_amb_y(y)
        real(8) :: y
    end subroutine
end module

! A host's access statement on a use-associated name changes only the host's
! re-export, so importing that name from the host by `use host, only:` fails.
module cc1_priv_reexport_m0
    integer :: x = 3
    integer :: y = 4
end module

module cc1_priv_reexport_named
    use cc1_priv_reexport_m0, only: x, z => y
    private :: x, z
end module

module cc1_priv_reexport_default
    use cc1_priv_reexport_m0, only: x
    private
end module

subroutine cc1_priv_reexport_use_named()
    use cc1_priv_reexport_named, only: x  ! {Error} Private variable `x` cannot be imported
end subroutine

subroutine cc1_priv_reexport_use_default()
    use cc1_priv_reexport_default, only: x  ! {Error} Private variable `x` cannot be imported
end subroutine

subroutine cc1_priv_reexport_use_renamed()
    use cc1_priv_reexport_named, only: z  ! {Error} Private variable `z` cannot be imported
end subroutine

! A function reference to a generic cannot resolve to a specific subroutine.
module cc1_generic_subroutine_m
implicit none
interface cc1_gen_sub
    module procedure cc1_gen_sub_spec
end interface
contains
    subroutine cc1_gen_sub_spec(i)
        integer, intent(in) :: i
    end subroutine cc1_gen_sub_spec
    subroutine cc1_gen_sub_local()
        integer :: b
        b = cc1_gen_sub(1)
    end subroutine cc1_gen_sub_local
end module cc1_generic_subroutine_m

subroutine cc1_gen_sub_use()
    use cc1_generic_subroutine_m, only: cc1_gen_sub
    integer :: b
    b = cc1_gen_sub(1)
end subroutine cc1_gen_sub_use

module cc1_generic_binding_m
implicit none
type :: cc1_gen_binding_t
contains
    procedure :: cc1_gen_binding_spec
    generic :: cc1_gen_binding => cc1_gen_binding_spec
end type cc1_gen_binding_t
contains
    subroutine cc1_gen_binding_spec(self, x)
        class(cc1_gen_binding_t), intent(in) :: self
        real, intent(in) :: x
    end subroutine cc1_gen_binding_spec
    subroutine cc1_gen_binding_use()
        type(cc1_gen_binding_t) :: t
        real :: y
        y = t%cc1_gen_binding(1.0)
    end subroutine cc1_gen_binding_use
end module cc1_generic_binding_m

! NAME= of bind(c) is a scalar default character constant expression.
module cc1_bind_c_name
    implicit none
    character(len=8) :: cc1_bind_name_var = "cc1_bnv"
    interface
        subroutine cc1_bind_name_int() bind(C, name=1)  ! {Error} the name= specifier in bind(c) must be of type character, found integer(4)
        end subroutine
        subroutine cc1_bind_name_array() bind(C, name=["ab", "cd"])  ! {Error} the name= specifier in bind(c) must be a scalar
        end subroutine
    end interface
    integer, bind(C, name=cc1_bind_name_var) :: cc1_bind_name_v  ! {Error} the name= specifier in bind(c) must be a constant expression
contains
    subroutine cc1_bind_name_sub() bind(C, name=cc1_bind_name_var)  ! {Error} the name= specifier in bind(c) must be a constant expression
    end subroutine
end module

subroutine cc1_bind_name_kind() bind(C, name=4_"x")  ! {Error} the name= specifier in bind(c) must be of default character kind
end subroutine

subroutine cc1_bind_name_undecl() bind(C, name=cc1_bind_name_nodecl)  ! {Error} Variable 'cc1_bind_name_nodecl' is not declared
end subroutine

! An INTENT(IN) pointer dummy is not distinguishable from an allocatable
! dummy (F2018 15.4.3.4.5). The generic is invalid in either order.
module cc1_intent_in_pointer_allocatable
    implicit none
    interface cc1_ptr_in_alloc
        module procedure cc1_ptr_in, cc1_alloc_s  ! {Error} ambiguous interfaces in generic 'cc1_ptr_in_alloc' for 'cc1_ptr_in' and 'cc1_alloc_s'
    end interface
contains
    subroutine cc1_ptr_in(x)
        real, pointer, intent(in) :: x(:)
    end subroutine
    subroutine cc1_alloc_s(x)
        real, allocatable, intent(inout) :: x(:)
    end subroutine
end module

! An array initializer must have the same shape as the declared array.
module cc1_initializer_shape
    implicit none
    integer :: cc1_xi(3) = [1, 2]  ! {Error} different shape for array initialization on dimension 1 (3 and 2)
contains
    subroutine cc1_initializer_shape_local()
        integer, parameter :: p(2, 2) = reshape([1, 2, 3, 4], [2, 2])
        integer :: yi(2, 3) = p  ! {Error} different shape for array initialization on dimension 2 (3 and 2)
        print *, yi
    end subroutine
end module

! A derived-type array initializer must have the same shape as the declared
! array.
module cc1_dt_initializer_shape
    implicit none
    type :: cc1_dt_shape_t
        integer :: a
    end type
    type(cc1_dt_shape_t) :: cc1_xt(3) = [cc1_dt_shape_t(1), cc1_dt_shape_t(2)]  ! {Error} different shape for array initialization on dimension 1 (3 and 2)
end module

! The STATUS argument of the EXIT extension must be an integer (#12319).
subroutine cc1_exit_status_real(status)
    real :: status
    call exit(status)  ! {Error} `status` argument of `exit` must be of integer type, but got real
end subroutine

! A namelist group object must be declared before the NAMELIST statement when
! implicit typing is disabled, also in an internal procedure (#12375).
subroutine cc1_namelist_host()
contains
    subroutine cc1_namelist_inner()
        namelist /g3/ hc  ! {Error} symbol 'hc' in namelist 'g3' must be declared before the namelist statement (or enable implicit typing with --implicit-typing)
    end subroutine
end subroutine

! An assumed-type dummy argument cannot be the variable of an implied DO
! (#12391).
subroutine cc1_implied_do_assumed_type(i)
    type(*) :: i
    print *, [(i, i = 1, 1)]  ! {Error} The implied do loop variable 'i' must be a scalar integer, not type(*)
end subroutine

! Two scalar variables of the same common block cannot be equivalenced
! (#12524).
subroutine cc1_equivalence_two_common_scalars()
    real :: a, b
    common /cc1_equivalence_scalars/ a, b
    equivalence (a, b)  ! {Error} equivalence between two common block variables is not allowed
end subroutine

! A NOPASS binding of a type declared outside a module must name a module
! procedure or an external procedure with an explicit interface; the next
! program unit is still processed (#12720).
subroutine cc1_nopass_binding_host()
    type :: cc1_nopass_t
    contains
        procedure, nopass :: g  ! {Error} 'g' must be a module procedure or an external procedure with an explicit interface
    end type
end subroutine

subroutine cc1_nopass_binding_next()
    integer :: i
    forall (i = 1:2)
    end forall
end subroutine

! An elemental procedure without the IMPURE prefix is pure, so it can neither
! reference an impure function nor call an impure subroutine (#12893).
module cc1_elemental_purity
    implicit none
    interface
        subroutine cc1_impure_s(x)
            real, intent(in) :: x
        end subroutine
    end interface
contains
    real function cc1_impure_h(x)
        real, intent(in) :: x
        print *, "side effect"
        cc1_impure_h = x
    end function

    elemental real function cc1_elemental_calls_function(x)
        real, intent(in) :: x
        cc1_elemental_calls_function = cc1_impure_h(x)  ! {Error} Call to impure procedure 'cc1_impure_h' is not allowed inside a PURE procedure
    end function

    elemental real function cc1_elemental_calls_subroutine(x)
        real, intent(in) :: x
        call cc1_impure_s(x)  ! {Error} Call to impure procedure 'cc1_impure_s' is not allowed inside a PURE procedure
        cc1_elemental_calls_subroutine = x
    end function
end module

! A requirement argument that is not declared in the requirement is reported,
! also when a template then passes the same argument twice in a REQUIRE
! statement for that requirement; the template only gets follow-on errors
! (#11344).
module cc1_requirement_undeclared_argument
    implicit none

    requirement cc1_op_r { T, U, V, op_func }  ! {Error} requirement argument 'u' has not been declared in requirement 'cc1_op_r'
        deferred type :: T
        deferred type :: V
        deferred interface
            pure elemental function op_func(lhs, rhs) result(res)
                type(T), intent(in) :: lhs
                type(T), intent(in) :: rhs
                type(V) :: res
            end function
        end interface
    end requirement

    template cc1_op_t { T, V, op_func }
        require :: cc1_op_r { T, T, V, op_func }
    contains
        pure elemental function cc1_call_op_func(x) result(res)
            type(T), intent(in) :: x
            type(V) :: res
            res = op_func(x, x)
        end function
    end template
end module

! The `&` that starts a continuation line is dropped by the prescanner; later
! errors must still be reported at their own column
subroutine cc1_continuation_ampersand_location()
    integer :: i
    i = 1 + &
        & 2
    i = "x"  ! {Error} Type mismatch in assignment, the types must be compatible
end subroutine

module cc1_io_named_constant
    type :: cc1_io_nc_t
        integer :: i
        character(len=8) :: s
    end type
    character(len=*), parameter :: cc1_io_nc_c = "abcdef"
    integer, parameter :: cc1_io_nc_a(2) = [1, 2]
    type(cc1_io_nc_t), parameter :: cc1_io_nc_k = cc1_io_nc_t(1, "abc")
contains
    subroutine cc1_io_nc_sub()
        integer :: ios, u
        open(newunit=u, file="x", iostat=ios, iomsg=cc1_io_nc_c(1:3))  ! {Error} Non-variable expression for `iomsg`
        write(*, *, iostat=cc1_io_nc_k%i) 1  ! {Error} Non-variable expression for `iostat`
        read(*, *, iostat=ios, iomsg=cc1_io_nc_k%s) u  ! {Error} Non-variable expression for `iomsg`
        close(unit=99, iostat=ios, iomsg=cc1_io_nc_c(1:3))  ! {Error} `iomsg` must be of type, String or StringPointer
        backspace(unit=99, iostat=ios, iomsg=cc1_io_nc_c(1:3))  ! {Error} `iomsg` must be a variable of type Character
        backspace(unit=99, iostat=cc1_io_nc_k%i)  ! {Error} `iostat` must be a variable of type, Integer  or IntegerPointer
        backspace(unit=99, iostat=ios, iomsg=cc1_io_nc_k%s)  ! {Error} `iomsg` must be a variable of type Character
        backspace(unit=99, iostat=cc1_io_nc_a(2))  ! {Error} `iostat` must be a variable of type, Integer  or IntegerPointer
    end subroutine
end module

module cc1_io_iomsg_scalar
    type :: cc1_io_scalar_t
        character(len=64) :: msgs(2)
    end type
contains
    subroutine cc1_io_scalar_sub()
        character(len=64) :: msgs(3)
        type(cc1_io_scalar_t) :: x
        integer :: ios
        close(unit=99, iostat=ios, iomsg=msgs(1:2))  ! {Error} `iomsg` must be scalar
        close(unit=99, iostat=ios, iomsg=x%msgs)  ! {Error} `iomsg` must be scalar
        close(unit=99, iostat=ios, iomsg=msgs)  ! {Error} `iomsg` must be scalar
        backspace(unit=99, iostat=ios, iomsg=msgs(1:2))  ! {Error} `iomsg` must be scalar
        backspace(unit=99, iostat=ios, iomsg=x%msgs)  ! {Error} `iomsg` must be scalar
        backspace(unit=99, iostat=ios, iomsg=msgs)  ! {Error} `iomsg` must be scalar
    end subroutine
end module

module cc1_close_iostat_variable
    integer, parameter :: cc1_close_iostat_fixed = 1
contains
    subroutine cc1_close_iostat_sub()
        integer :: ios
        close(unit=99, iostat=ios + 1)  ! {Error} `iostat` must be a variable of type, Integer or IntegerPointer
        close(unit=99, iostat=cc1_close_iostat_fixed)  ! {Error} `iostat` must be a variable of type, Integer or IntegerPointer
    end subroutine
end module

! The rank of a `select rank` selector is not known after `end select`
subroutine cc1_select_rank_logical_after_end_select(x)
    logical, intent(in) :: x(..)
    select rank (x)
    rank (0)
        print *, x
    end select
    if (x) print *, "x"  ! {Error} Expected logical expression in if statement
end subroutine

! An assumed-rank array is not a scalar object outside a `rank (0)` block
module cc1_select_rank_component_base
    implicit none
    type :: cc1_sr_t
        integer :: v = 0
    end type
contains
    subroutine cc1_sr_after_end_select(x)
        type(cc1_sr_t), intent(inout) :: x(..)
        select rank (x)
        rank (0)
            x%v = 1
        end select
        x%v = 3  ! {Error} assumed-rank array 'x' cannot be used as the base of a component or binding reference
    end subroutine

    subroutine cc1_sr_no_select_rank(x)
        type(cc1_sr_t), intent(inout) :: x(..)
        x%v = 3  ! {Error} assumed-rank array 'x' cannot be used as the base of a component or binding reference
    end subroutine

    subroutine cc1_sr_rank_default(x)
        type(cc1_sr_t), intent(inout) :: x(..)
        integer :: k
        select rank (x)
        rank default
            k = x%v  ! {Error} assumed-rank array 'x' cannot be used as the base of a component or binding reference
        end select
    end subroutine
end module

! Only the selector of a `rank (0)` block may be allocated without bounds
module cc1_select_rank_allocate
    implicit none
contains
    subroutine cc1_sra_after_end_select(slot)
        integer, allocatable, intent(inout) :: slot(..)
        select rank (slot)
        rank (0)
            allocate(slot)
        end select
        allocate(slot)  ! {Error} Allocate for arrays should have dimensions specified, found only array variable with no dimensions
    end subroutine

    subroutine cc1_sra_rank_1(slot)
        integer, allocatable, intent(inout) :: slot(..)
        select rank (slot)
        rank (1)
            allocate(slot)  ! {Error} Allocate for arrays should have dimensions specified, found only array variable with no dimensions
        end select
    end subroutine

    subroutine cc1_sra_rank_default(slot)
        integer, allocatable, intent(inout) :: slot(..)
        select rank (slot)
        rank (0)
            allocate(slot)
        rank default
            allocate(slot)  ! {Error} Allocate for arrays should have dimensions specified, found only array variable with no dimensions
        end select
    end subroutine

    subroutine cc1_sra_other_procedure(slot)
        integer, allocatable, intent(inout) :: slot(..)
        allocate(slot)  ! {Error} Allocate for arrays should have dimensions specified, found only array variable with no dimensions
    end subroutine
end module

! Diagnostics for atan, atand and atanpi name them, not the atan2, atan2d and
! atan2pi intrinsics that their two-argument forms are.
subroutine cc1_two_argument_atan_errors()
    complex :: cc1_ta_z
    real :: cc1_ta_r
    cc1_ta_z = (1.0, 0.0)
    cc1_ta_r = atan(cc1_ta_z, cc1_ta_z)  ! {Error} arguments 'y' and 'x' of the 'atan' intrinsic must be real, found complex(4) and complex(4)
    cc1_ta_r = atand(1, 2.0)  ! {Error} arguments 'y' and 'x' of the 'atand' intrinsic must be real, found integer(4) and real(4)
    cc1_ta_r = atanpi(cc1_ta_r, cc1_ta_z)  ! {Error} arguments 'y' and 'x' of the 'atanpi' intrinsic must be real, found real(4) and complex(4)
    cc1_ta_r = atan(y=1.0, z=2.0)  ! {Error} No matching signature found for intrinsic atan
    cc1_ta_r = atand(y=1.0, z=2.0)  ! {Error} No matching signature found for intrinsic atand
    cc1_ta_r = atanpi(y=1.0, z=2.0)  ! {Error} No matching signature found for intrinsic atanpi
    cc1_ta_r = atan()  ! {Error} Incorrect number of arguments passed to the 'atan' intrinsic. It accepts at least 1 and at most 2 arguments.
    cc1_ta_r = atand(1.0, 2.0, 3.0)  ! {Error} Incorrect number of arguments passed to the 'atand' intrinsic. It accepts at least 1 and at most 2 arguments.
    cc1_ta_r = atanpi()  ! {Error} Incorrect number of arguments passed to the 'atanpi' intrinsic. It accepts at least 1 and at most 2 arguments.
end subroutine cc1_two_argument_atan_errors

! `pack` `vector` and `unpack` `field` must match the type and kind of `array` and `vector`
module cc1_pack_unpack_kind
    implicit none
    real(16), parameter :: cc1_puk_p(2) = pack([1.5_8, 2.5_8, 3.5_8], [.true., .false., .false.], [9.0_16, 8.0_16])  ! {Error} `array` and `vector` arguments of `pack` must have the same type and kind, but got real(8) and real(16)
    real(16), parameter :: cc1_puk_u(3) = unpack([1.5_16, 2.5_16], [.true., .false., .true.], 7.0)  ! {Error} `vector` and `field` arguments of `unpack` must have the same type and kind, but got real(16) and real(4)
end module

! The rank of an array is at most 15, so DIM of LBOUND and UBOUND of an
! assumed-rank array must be between 1 and 15.
subroutine cc1_assumed_rank_bound_dim(c)
    real, intent(in) :: c(..)
    print *, lbound(c, 0)  ! {Error} `dim` argument of `lbound` must be between 1 and 15 for an assumed-rank array
    print *, ubound(c, 16)  ! {Error} `dim` argument of `ubound` must be between 1 and 15 for an assumed-rank array
end subroutine

! Diagnostics for a specific intrinsic name it, not the generic intrinsic
! that it is mapped to.
subroutine cc1_specific_intrinsic_name_errors()
    double precision :: cc1_sn_y, cc1_sn_x, cc1_sn_d
    integer :: cc1_sn_i
    complex :: cc1_sn_z
    cc1_sn_y = 1; cc1_sn_x = 1; cc1_sn_z = (1.0, 2.0)
    cc1_sn_d = datan(cc1_sn_y, cc1_sn_x)  ! {Error} Incorrect number of arguments passed to the 'datan' intrinsic. It accepts exactly 1 arguments.
    cc1_sn_d = dsin(1d0, 2d0)  ! {Error} Incorrect number of arguments passed to the 'dsin' intrinsic. It accepts exactly 1 arguments.
    cc1_sn_d = dabs(1d0, 2d0)  ! {Error} Incorrect number of arguments passed to the 'dabs' intrinsic. It accepts exactly 1 arguments.
    cc1_sn_d = dsqrt(1d0, 2d0)  ! {Error} Incorrect number of arguments passed to the 'dsqrt' intrinsic. It accepts exactly 1 arguments.
    cc1_sn_d = dexp(1d0, 2d0)  ! {Error} Incorrect number of arguments passed to the 'dexp' intrinsic. It accepts exactly 1 arguments.
    cc1_sn_i = iabs(1, 2)  ! {Error} Incorrect number of arguments passed to the 'iabs' intrinsic. It accepts exactly 1 arguments.
    cc1_sn_d = dsin()  ! {Error} Incorrect number of arguments passed to the 'dsin' intrinsic. It accepts exactly 1 arguments.
    cc1_sn_d = dmod(p=2d0)  ! {Error} Incorrect number of arguments passed to the 'dmod' intrinsic. It accepts exactly 2 arguments.
    cc1_sn_d = dsin(y=1d0)  ! {Error} No matching signature found for intrinsic dsin
    cc1_sn_d = dsign(1d0, a=2d0)  ! {Error} No matching signature found for intrinsic dsign
    cc1_sn_d = realpart(cc1_sn_z, [4, 4])  ! {Error} `kind` argument of `realpart` intrinsic must be a scalar
end subroutine

! The x argument of atan2, atan2d and atan2pi, and of the two-argument forms
! of atan, atand and atanpi, must have the same kind as the y argument.
subroutine cc1_atan2_kind_errors()
    real(8) :: cc1_a2k_y
    real :: cc1_a2k_x, cc1_a2k_r
    real(8), parameter :: cc1_a2k_p = atan2pi(1.0, 1.0d0)  ! {Error} arguments of the 'atan2pi' intrinsic must have the same type and kind, found real(4) and real(8)
    cc1_a2k_y = 1.0d0
    cc1_a2k_x = 1.0
    cc1_a2k_r = atan2(cc1_a2k_y, cc1_a2k_x)  ! {Error} arguments of the 'atan2' intrinsic must have the same type and kind, found real(8) and real(4)
    cc1_a2k_r = atan2(1.0, 1.0d0)  ! {Error} arguments of the 'atan2' intrinsic must have the same type and kind, found real(4) and real(8)
    cc1_a2k_r = atan2d(cc1_a2k_x, cc1_a2k_y)  ! {Error} arguments of the 'atan2d' intrinsic must have the same type and kind, found real(4) and real(8)
    cc1_a2k_r = atan(cc1_a2k_y, cc1_a2k_x)  ! {Error} arguments 'y' and 'x' of the 'atan' intrinsic must have the same kind, found real(8) and real(4)
    cc1_a2k_r = atand(1.0d0, 1.0)  ! {Error} arguments 'y' and 'x' of the 'atand' intrinsic must have the same kind, found real(8) and real(4)
end subroutine

! `array` of `findloc` must be of intrinsic type and in type conformance with `value`
subroutine cc1_findloc_type_conformance()
    type :: cc1_ftc_t
        integer :: k
    end type
    type(cc1_ftc_t) :: cc1_ftc_x(2)
    logical :: cc1_ftc_l(2)
    real :: cc1_ftc_r(2)
    cc1_ftc_x%k = 1
    cc1_ftc_l = .true.
    cc1_ftc_r = 1.0
    print *, findloc([1, 2], .true.)  ! {Error} `array` and `value` arguments of `findloc` must be in type conformance, but got integer(4) and logical(4)
    print *, findloc(cc1_ftc_l, (1.0, 0.0))  ! {Error} `array` and `value` arguments of `findloc` must be in type conformance, but got logical(4) and complex(4)
    print *, findloc(cc1_ftc_r, .false.)  ! {Error} `array` and `value` arguments of `findloc` must be in type conformance, but got real(4) and logical(4)
    print *, findloc(cc1_ftc_x, 1)  ! {Error} `array` argument of `findloc` must be of intrinsic type, but got type(cc1_ftc_t)
    print *, findloc(cc1_ftc_r, [1, 2])  ! {Error} `value` argument of `findloc` must be a scalar of integer, real, logical, character or complex type
end subroutine

! A real or complex scalar cannot initialize a logical array
subroutine cc1_logical_array_numeric_init()
    complex(10), parameter :: cc1_lani_z = (1.0_10, 2.0_10)
    logical :: cc1_lani_a(2) = cc1_lani_z  ! {Error} type mismatch in initialization: `complex` cannot be assigned to `logical[:]`
    logical :: cc1_lani_b(2) = (1.0_8, 2.0_8)  ! {Error} type mismatch in initialization: `complex` cannot be assigned to `logical[:]`
    logical :: cc1_lani_c(2) = 1.5  ! {Error} type mismatch in initialization: `real` cannot be assigned to `logical[:]`
end subroutine

! An internal file is a variable, so a character named constant or a subobject
! of one cannot be the unit of a READ or WRITE statement.
subroutine cc1_internal_file_named_constant()
    type :: cc1_ifnc_t
        character(len=8) :: c
    end type
    character(len=8), parameter :: cc1_ifnc_s = "42"
    character(len=8), parameter :: cc1_ifnc_a(2) = ["1", "2"]
    type(cc1_ifnc_t), parameter :: cc1_ifnc_p = cc1_ifnc_t("7")
    integer, parameter :: cc1_ifnc_u = 6
    integer :: cc1_ifnc_i
    write(cc1_ifnc_s, '(i3)') 42  ! {Error} internal file must be a variable, not a named constant
    write(unit=cc1_ifnc_s, fmt='(i3)') 42  ! {Error} internal file must be a variable, not a named constant
    read(cc1_ifnc_s, *) cc1_ifnc_i  ! {Error} internal file must be a variable, not a named constant
    read(unit=cc1_ifnc_s, fmt=*) cc1_ifnc_i  ! {Error} internal file must be a variable, not a named constant
    read(cc1_ifnc_s(1:2), *) cc1_ifnc_i  ! {Error} internal file must be a variable, not a named constant
    write(cc1_ifnc_a(1), *) 1  ! {Error} internal file must be a variable, not a named constant
    read(cc1_ifnc_a, *) cc1_ifnc_i  ! {Error} internal file must be a variable, not a named constant
    write(cc1_ifnc_p%c, *) 1  ! {Error} internal file must be a variable, not a named constant
    write(cc1_ifnc_u, *) cc1_ifnc_s
    write(6, *) cc1_ifnc_a
end subroutine

! An input item and the do variable of an io-implied-do are variables, so a
! named constant or a subobject of one cannot be either.
subroutine cc1_read_item_named_constant()
    type :: cc1_rinc_t
        integer :: i
    end type
    integer, parameter :: cc1_rinc_n = 1
    integer, parameter :: cc1_rinc_a(2) = [1, 2]
    character(len=4), parameter :: cc1_rinc_c = "abcd"
    type(cc1_rinc_t), parameter :: cc1_rinc_p = cc1_rinc_t(3)
    integer :: cc1_rinc_x(3), cc1_rinc_j
    read(*, *) cc1_rinc_n  ! {Error} input item must be a variable, not a named constant
    read(*, *) cc1_rinc_a(1)  ! {Error} input item must be a variable, not a named constant
    read(*, *) cc1_rinc_a  ! {Error} input item must be a variable, not a named constant
    read(*, *) cc1_rinc_c(1:2)  ! {Error} input item must be a variable, not a named constant
    read(*, *) cc1_rinc_c  ! {Error} input item must be a variable, not a named constant
    read(*, *) cc1_rinc_p%i  ! {Error} input item must be a variable, not a named constant
    read(*, *) cc1_rinc_x(1), (cc1_rinc_a(cc1_rinc_j), cc1_rinc_j = 1, 2)  ! {Error} input item must be a variable, not a named constant
    read(*, *) (cc1_rinc_x(cc1_rinc_n), cc1_rinc_n = 1, 3)  ! {Error} implied-do variable cannot be a named constant
    write(*, *) (cc1_rinc_x(cc1_rinc_n), cc1_rinc_n = 1, 3)  ! {Error} implied-do variable cannot be a named constant
    print *, (cc1_rinc_x(cc1_rinc_n), cc1_rinc_n = 1, 3)  ! {Error} implied-do variable cannot be a named constant
    write(*, *) cc1_rinc_n, cc1_rinc_a, cc1_rinc_c(1:2), cc1_rinc_p%i
    write(*, *) (cc1_rinc_a(cc1_rinc_j), cc1_rinc_j = 1, 2)
    print *, cc1_rinc_n, (cc1_rinc_a(cc1_rinc_j), cc1_rinc_j = 1, 2)
end subroutine

! The SIZE= of a READ, and the IOSTAT= and IOMSG= of REWIND, FLUSH and
! ENDFILE, are variables that the statement defines.
subroutine cc1_io_specifier_named_constant()
    integer, parameter :: cc1_iosnc_n = 0
    character(len=20), parameter :: cc1_iosnc_m = ""
    character(len=10) :: cc1_iosnc_c
    read(*, '(a)', advance='no', size=cc1_iosnc_n) cc1_iosnc_c  ! {Error} non-variable expression for `size`
    rewind(10, iostat=cc1_iosnc_n)  ! {Error} non-variable expression for `iostat`
    rewind(10, iomsg=cc1_iosnc_m)  ! {Error} non-variable expression for `iomsg`
    flush(10, iostat=cc1_iosnc_n)  ! {Error} non-variable expression for `iostat`
    flush(10, iomsg=cc1_iosnc_m)  ! {Error} non-variable expression for `iomsg`
    endfile(10, iostat=cc1_iosnc_n)  ! {Error} non-variable expression for `iostat`
    endfile(10, iomsg=cc1_iosnc_m)  ! {Error} non-variable expression for `iomsg`
end subroutine

! Every INQUIRE specifier other than UNIT=, FILE= and ERR= is a variable that
! the statement defines.
subroutine cc1_inquire_named_constant()
    integer, parameter :: cc1_inqnc_n = 0
    logical, parameter :: cc1_inqnc_l = .false.
    character(len=20), parameter :: cc1_inqnc_s = ""
    character(len=20), parameter :: cc1_inqnc_a(2) = ["", ""]
    inquire(10, exist=cc1_inqnc_l)  ! {Error} exist in inquire must be a definable variable
    inquire(file="cc1.txt", opened=cc1_inqnc_l)  ! {Error} opened in inquire must be a definable variable
    inquire(10, named=cc1_inqnc_l)  ! {Error} named in inquire must be a definable variable
    inquire(10, pending=cc1_inqnc_l)  ! {Error} pending in inquire must be a definable variable
    inquire(10, number=cc1_inqnc_n)  ! {Error} number in inquire must be a definable variable
    inquire(10, recl=cc1_inqnc_n)  ! {Error} recl in inquire must be a definable variable
    inquire(10, nextrec=cc1_inqnc_n)  ! {Error} nextrec in inquire must be a definable variable
    inquire(10, iostat=cc1_inqnc_n)  ! {Error} iostat in inquire must be a definable variable
    inquire(10, iomsg=cc1_inqnc_s)  ! {Error} iomsg in inquire must be a definable variable
    inquire(10, name=cc1_inqnc_s)  ! {Error} name in inquire must be a definable variable
    inquire(10, access=cc1_inqnc_a(1))  ! {Error} access in inquire must be a definable variable
    inquire(10, form=cc1_inqnc_s(1:5))  ! {Error} form in inquire must be a definable variable
    inquire(10, action=cc1_inqnc_s)  ! {Error} action in inquire must be a definable variable
    inquire(10, position=cc1_inqnc_s)  ! {Error} position in inquire must be a definable variable
    inquire(10, encoding=cc1_inqnc_s)  ! {Error} encoding in inquire must be a definable variable
    inquire(10, round=cc1_inqnc_s)  ! {Error} round in inquire must be a definable variable
    inquire(iolength=cc1_inqnc_n) 1.0  ! {Error} iolength in inquire must be a definable variable
end subroutine

! The result of nint, floor, ceiling and int of a real(10) or real(16)
! constant must fit its integer kind.
subroutine cc1_extended_real_to_integer_overflow()
    integer(1) :: cc1_ero_i1
    integer(2) :: cc1_ero_i2
    integer :: cc1_ero_i4
    integer(8) :: cc1_ero_i8
    cc1_ero_i2 = nint(40000.0_10, 2)  ! {Error} Result of `nint` overflows its kind(2)
    cc1_ero_i2 = floor(40000.5_10, 2)  ! {Error} Result of `floor` overflows its kind(2)
    cc1_ero_i1 = ceiling(300.5_10, 1)  ! {Error} Result of `ceiling` overflows its kind(1)
    cc1_ero_i4 = int(3.0e9_10)  ! {Error} Result of `int` overflows its kind(4)
    cc1_ero_i8 = int(1.0e19_10, 8)  ! {Error} Result of `int` overflows its kind(8)
    cc1_ero_i2 = nint(40000.0_16, 2)  ! {Error} Result of `nint` overflows its kind(2)
    cc1_ero_i4 = floor(3.0e9_16)  ! {Error} Result of `floor` overflows its kind(4)
    cc1_ero_i1 = ceiling(300.5_16, 1)  ! {Error} Result of `ceiling` overflows its kind(1)
    cc1_ero_i2 = int(-40000.5_16, 2)  ! {Error} Result of `int` overflows its kind(2)
end subroutine

! The argument of RANK must be a data object, not an expression that reads a
! variable.
module cc1_rank_data_object
implicit none
contains
    function cc1_rdo_f() result(r)
        integer :: r(3)
        r = 1
    end function cc1_rdo_f
    subroutine cc1_rdo_use()
        integer :: a(2, 3)
        print *, rank(a(1, :) + cc1_rdo_f())  ! {Error} the argument of the `rank` intrinsic must be a data object
        print *, rank(-(a * 2.0))  ! {Error} the argument of the `rank` intrinsic must be a data object
        print *, rank(merge(a, a, .true.))  ! {Error} the argument of the `rank` intrinsic must be a data object
    end subroutine cc1_rdo_use
end module cc1_rank_data_object

! Without --implicit-interface, a name that has only a scalar type
! declaration and is referenced with an argument list is a function with an
! implicit interface, not an array or a substring.
subroutine cc1_typed_external_function_call(n, x, l, r, cc1_tefc_d)
    integer :: n, l, cc1_tefc_d, cc1_tefc_f1, cc1_tefc_f2, cc1_tefc_f3
    real :: x(n), r, cc1_tefc_g1, cc1_tefc_g2
    l = cc1_tefc_f1(n, x)  ! {Error} function interface must be specified explicitly
    l = cc1_tefc_f2(n)  ! {Error} function interface must be specified explicitly
    l = cc1_tefc_f3(1.0)  ! {Error} function interface must be specified explicitly
    r = cc1_tefc_g1()  ! {Error} function interface must be specified explicitly
    print *, cc1_tefc_g2(r)  ! {Error} function interface must be specified explicitly
    if (cc1_tefc_d(n) > 0) l = 1  ! {Error} function interface must be specified explicitly
end subroutine

! A section `f(1:2)` cannot be a function reference and a keyword argument
! `f(x=n)` requires an explicit interface, so neither suggests
! --implicit-interface.
subroutine cc1_typed_external_section_or_keyword(n, l)
    integer :: n, l, cc1_tesk_f1, cc1_tesk_f2
    l = cc1_tesk_f1(1:2)  ! {Error} Type mismatch in assignment
    l = cc1_tesk_f2(x=n)  ! {Error} Array reference is not allowed on scalar variable
end subroutine

! A value of a DATA implied-DO must have a type that can initialize the
! element, as in the other DATA forms: integer cannot initialize logical.
subroutine cc1_data_implied_do_type_errors()
    integer :: i
    real :: cc1_didt_x(2)
    logical :: cc1_didt_l(2)
    data (cc1_didt_x(i), i=1,2) / 1, 'a' /  ! {Error} Cannot initialize real(4) variable with character(len=1) value in DATA statement
    data (cc1_didt_l(i), i=1,2) / 1, 0 /  ! {Error} Cannot initialize logical(4) variable with integer(4) value in DATA statement
end subroutine

! EOR= is only allowed in a READ statement.
subroutine cc1_write_eor()
    integer :: cc1_we_x
    cc1_we_x = 1
    write (*, '(i0)', advance='no', eor=10) cc1_we_x  ! {Error} `eor` is only supported for READ statements
10  continue
end subroutine

! A READ with ERR= and an undefined FORMAT label is diagnosed once.
subroutine cc1_read_err_bad_format()
    integer :: cc1_rebf_x
    read (*, 300, err=10) cc1_rebf_x  ! {Error} The label 300 does not point to any format statement
10  continue
end subroutine

! The interface named by a procedure declaration statement must be a
! procedure with an explicit interface.
subroutine cc1_procedure_interface_not_procedure()
    integer :: cc1_pinp_i
    procedure(cc1_pinp_i), pointer :: cc1_pinp_p  ! {Error} 'cc1_pinp_i' is not a procedure with an explicit interface, so it cannot be the interface of a procedure declaration statement
end subroutine

! An entity declared by a procedure declaration statement must be declared
! before it is named as an interface, so such declarations cannot name each
! other or themselves.
subroutine cc1_procedure_interface_declared_later()
    procedure(cc1_pidl_a), pointer :: cc1_pidl_b  ! {Error} Interface 'cc1_pidl_a' is referenced but not defined
    procedure(cc1_pidl_b), pointer :: cc1_pidl_a  ! {Error} 'cc1_pidl_a' is used as a procedure interface before this procedure declaration statement declares it
    procedure(cc1_pidl_c), pointer :: cc1_pidl_c  ! {Error} 'cc1_pidl_c' is used as a procedure interface before this procedure declaration statement declares it
end subroutine

! A PARAMETER statement initializer is a constant expression, as the
! initializer of a type declaration with the parameter attribute is.
subroutine cc1_conditional_expr_in_parameter_stmt()
    integer :: cc1_cepp_k
    parameter (cc1_cepp_k = ( .true. ? 1 : 0 ))  ! {Error} a conditional expression is not allowed in a constant expression
end subroutine

! compiler_version() after an earlier error is still reported cleanly.
subroutine cc1_compiler_version_after_error()
    use, intrinsic :: iso_fortran_env, only: compiler_version
    integer :: cc1_cvae_i
    cc1_cvae_i = cc1_cvae_undeclared  ! {Error} Variable 'cc1_cvae_undeclared' is not declared
    print *, compiler_version()
end subroutine

! The `target` argument of `associated` must be a pointer or target
! variable or function, not an arbitrary expression.
subroutine associated_target_not_variable_in_continue_compilation_1()
    implicit none
    integer, pointer :: a(:)
    a => null()
    if (associated(a, 11)) print *, "bad"  ! {Error} 'target' argument of 'associated' intrinsic must be a pointer or target variable or function
end subroutine

! C938 and C940: the derived-type-spec of an ALLOCATE statement specifies the
! declared type of a nonpolymorphic allocate-object, or an extension of the
! declared type of a polymorphic one, with the same kind type parameter values.
subroutine cc1_allocate_derived_type_spec()
    type :: cc1_adts_pt(k)
        integer, kind :: k = 4
        real(k) :: x
    end type
    type, extends(cc1_adts_pt) :: cc1_adts_ext(m)
        integer, kind :: m = 4
    end type
    type :: cc1_adts_plain
        integer :: v
    end type
    type :: cc1_adts_other
        integer :: v
    end type
    type(cc1_adts_pt(4)), allocatable :: cc1_adts_s
    class(cc1_adts_pt(4)), allocatable :: cc1_adts_p
    type(cc1_adts_plain), allocatable :: cc1_adts_q
    integer, allocatable :: cc1_adts_i
    allocate(cc1_adts_pt(8) :: cc1_adts_s)  ! {Error} the kind type parameter values of the type-spec must be the same as those of the allocate-object
    allocate(cc1_adts_ext(8, 4) :: cc1_adts_p)  ! {Error} the kind type parameter values of the type-spec must be the same as those of the allocate-object
    allocate(cc1_adts_plain :: cc1_adts_p)  ! {Error} the type-spec must specify an extension of the declared type of the polymorphic allocate-object
    allocate(cc1_adts_ext(4, 4) :: cc1_adts_s)  ! {Error} the type-spec must specify the declared type of the nonpolymorphic allocate-object
    allocate(cc1_adts_other :: cc1_adts_q)  ! {Error} the type-spec must specify the declared type of the nonpolymorphic allocate-object
    allocate(cc1_adts_pt :: cc1_adts_i)  ! {Error} the type-spec must specify the declared type of the nonpolymorphic allocate-object
    allocate(cc1_adts_plain(4) :: cc1_adts_q)  ! {Error} derived type `cc1_adts_plain` has no type parameters
    allocate(cc1_adts_pt(*) :: cc1_adts_s)  ! {Error} the value of the kind type parameter `k` of `cc1_adts_pt` must be a constant expression, not `*`
    allocate(cc1_adts_pt(k=:) :: cc1_adts_s)  ! {Error} the value of the kind type parameter `k` of `cc1_adts_pt` must be a constant expression, not `:`
end subroutine

! A kind type parameter of the derived-type-spec of a type guard is a
! constant expression, not `*` or `:`.
subroutine cc1_type_guard_kind_star(cc1_tgks_x)
    type :: cc1_tgks_pt(k)
        integer, kind :: k = 4
        real(k) :: x
    end type
    class(*), intent(in) :: cc1_tgks_x
    select type (cc1_tgks_x)
    type is (cc1_tgks_pt(k=*))  ! {Error} the value of the kind type parameter `k` of `cc1_tgks_pt` must be a constant expression, not `*`
    end select
    select type (cc1_tgks_x)
    class is (cc1_tgks_pt(*))  ! {Error} the value of the kind type parameter `k` of `cc1_tgks_pt` must be a constant expression, not `*`
    end select
end subroutine

! C7122: each ac-value of an array constructor with a derived-type-spec is of
! the type it specifies, with the same kind type parameter values.
subroutine cc1_array_constructor_derived_type_spec()
    type :: cc1_acdts_pt(k)
        integer, kind :: k = 4
        real(k) :: x
    end type
    type :: cc1_acdts_plain
        integer :: v
    end type
    type :: cc1_acdts_other
        integer :: v
    end type
    type(cc1_acdts_pt(8)) :: cc1_acdts_a, cc1_acdts_arr(2)
    type(cc1_acdts_pt(4)) :: cc1_acdts_c
    type(cc1_acdts_plain) :: cc1_acdts_p, cc1_acdts_parr(2)
    type(cc1_acdts_other) :: cc1_acdts_o
    cc1_acdts_arr = [cc1_acdts_pt(8) :: cc1_acdts_a, cc1_acdts_c]  ! {Error} the kind type parameter values of an array constructor value must be the same as those of the type-spec
    cc1_acdts_arr = [cc1_acdts_pt :: cc1_acdts_a]  ! {Error} the kind type parameter values of an array constructor value must be the same as those of the type-spec
    cc1_acdts_parr = [cc1_acdts_plain :: cc1_acdts_p, cc1_acdts_o]  ! {Error} an array constructor value must be of the derived type that the type-spec specifies
end subroutine

! ACCESS='APPEND' is a non-standard extension: sequential access positioned
! at the end of the file. The standard spelling is access='sequential',
! position='append'.
subroutine cc1_access_append_extension()
    implicit none
    integer :: cc1_aa_u
    open(newunit=cc1_aa_u, file='cc1_access_append.txt', access='append')
end subroutine cc1_access_append_extension

! An input item cannot be the variable of an implied-do loop around it.
subroutine cc1_read_item_is_implied_do_var()
    character(8) :: cc1_riv_s
    integer :: cc1_riv_a(4), cc1_riv_i, cc1_riv_j
    cc1_riv_s = "1 2 3 4"
    read(cc1_riv_s, *) (cc1_riv_a(cc1_riv_i), cc1_riv_i, cc1_riv_i = 1, 2)  ! {Error} input item cannot be the variable of an implied-do loop that contains it
    read(cc1_riv_s, *) ((cc1_riv_a(cc1_riv_j), cc1_riv_i, cc1_riv_j = 1, 2), cc1_riv_i = 1, 2)  ! {Error} input item cannot be the variable of an implied-do loop that contains it
end subroutine

! A binding cannot name an internal procedure (#14918).
subroutine cc1_binding_internal_procedure()
    type :: cc1_bip_t
        integer :: i = 0
    contains
        procedure :: cc1_bip_set  ! {Error} 'cc1_bip_set' must be a module procedure or an external procedure with an explicit interface
    end type
contains
    subroutine cc1_bip_set(self, i)
        class(cc1_bip_t), intent(inout) :: self
        integer, intent(in) :: i
        self%i = i
    end subroutine
end subroutine

! A binding of a type declared in an internal procedure cannot name a sibling
! internal procedure (#14918).
subroutine cc1_binding_sibling_internal_procedure()
contains
    subroutine cc1_bsip_set(self, i)
        class(*), intent(inout) :: self
        integer, intent(in) :: i
    end subroutine
    subroutine cc1_bsip_h()
        type :: cc1_bsip_t
        contains
            procedure, nopass :: cc1_bsip_set  ! {Error} 'cc1_bsip_set' must be a module procedure or an external procedure with an explicit interface
        end type
    end subroutine
end subroutine

! DIMENSION on an untyped entity under IMPLICIT NONE must produce a semantic
! error even when the entity is not referenced (#19858).
subroutine cc1_dimension_implicit_none()
    implicit none
    dimension a(3)  ! {Error} variable 'a' has no explicit type
end subroutine

! PURE constraints apply inside BLOCK and ASSOCIATE constructs (#12911).
module cc1_pure_block_mod
    implicit none
contains
    subroutine cc1_pb_impure_sub()
        print *, "impure"
    end subroutine

    integer function cc1_pb_impure_fn(x)
        integer, intent(in) :: x
        print *, x
        cc1_pb_impure_fn = x
    end function

    pure real function cc1_pb_print_in_block(x)
        real, intent(in) :: x
        cc1_pb_print_in_block = x
        block
            print *, "side effect"  ! {Error} PRINT statement is not allowed inside a PURE procedure
        end block
    end function

    pure real function cc1_pb_call_in_block(x)
        real, intent(in) :: x
        cc1_pb_call_in_block = x
        block
            call cc1_pb_impure_sub()  ! {Error} Call to impure procedure 'cc1_pb_impure_sub' is not allowed inside a PURE procedure
        end block
    end function

    pure real function cc1_pb_print_in_associate(x)
        real, intent(in) :: x
        cc1_pb_print_in_associate = x
        associate(y => x)
            print *, y  ! {Error} PRINT statement is not allowed inside a PURE procedure
        end associate
    end function

    pure real function cc1_pb_call_in_associate(x)
        real, intent(in) :: x
        cc1_pb_call_in_associate = x
        associate(y => x)
            call cc1_pb_impure_sub()  ! {Error} Call to impure procedure 'cc1_pb_impure_sub' is not allowed inside a PURE procedure
        end associate
    end function

    pure integer function cc1_pb_nested_impure_fn(x)
        integer, intent(in) :: x
        associate(y => x)
            block
                cc1_pb_nested_impure_fn = cc1_pb_impure_fn(y)  ! {Error} Call to impure procedure 'cc1_pb_impure_fn' is not allowed inside a PURE procedure
            end block
        end associate
    end function
end module cc1_pure_block_mod

! Invalid calls to dble, float, and dfloat must be diagnosed rather than
! silently returning 0 (#17356).
subroutine cc1_dble_float_dfloat_args()
    implicit none
    print *, dble()
    print *, float(x=2)
    print *, dfloat(x=2)
end subroutine

! C1584: the result of a pure function shall not be both polymorphic and
! allocatable, or have a polymorphic allocatable ultimate component (#16109).
module cc1_pure_poly_result
    implicit none
    type :: cc1_ppr_t
        integer :: i = 0
    end type
    type :: cc1_ppr_w
        class(cc1_ppr_t), allocatable :: c
    end type
    type :: cc1_ppr_w2
        type(cc1_ppr_w) :: inner
    end type
    type, extends(cc1_ppr_w) :: cc1_ppr_e
    end type
    abstract interface
        pure function cc1_ppr_iface() result(r)
            import :: cc1_ppr_w
            type(cc1_ppr_w) :: r  ! {Error} result 'r' of pure function 'cc1_ppr_iface' cannot have a polymorphic allocatable ultimate component
        end function
    end interface
contains
    pure function cc1_ppr_comp() result(r)
        type(cc1_ppr_w) :: r  ! {Error} result 'r' of pure function 'cc1_ppr_comp' cannot have a polymorphic allocatable ultimate component
    end function
    pure function cc1_ppr_nested(n) result(r)
        integer, intent(in) :: n
        type(cc1_ppr_w2) :: r(n)  ! {Error} result 'r' of pure function 'cc1_ppr_nested' cannot have a polymorphic allocatable ultimate component
    end function
    elemental function cc1_ppr_parent(i) result(r)
        integer, intent(in) :: i
        type(cc1_ppr_e) :: r  ! {Error} result 'r' of pure function 'cc1_ppr_parent' cannot have a polymorphic allocatable ultimate component
    end function
    pure function cc1_ppr_class() result(r)
        class(cc1_ppr_t), allocatable :: r  ! {Error} result 'r' of pure function 'cc1_ppr_class' cannot be both polymorphic and allocatable
        allocate(r)
    end function
    pure function cc1_ppr_star() result(r)
        class(*), allocatable :: r(:)  ! {Error} result 'r' of pure function 'cc1_ppr_star' cannot be both polymorphic and allocatable
        allocate(integer :: r(1))
    end function
end module cc1_pure_poly_result

! A private component is accessible only within the module that defines its
! type (#16146).
module cc1_private_component_def
    implicit none
    private
    public :: cc1_pc_t, cc1_pc_outer_t, cc1_pc_iface
    type :: cc1_pc_t
        private
        integer :: n = 7
        integer, public :: pub = 1
        integer :: arr(2) = 0
        procedure(cc1_pc_iface), pointer, nopass :: pp => null()
    end type
    type :: cc1_pc_outer_t
        integer :: k = 0
        type(cc1_pc_t) :: inner
        integer, private :: hidden = 0
    end type
    abstract interface
        subroutine cc1_pc_iface()
        end subroutine
    end interface
end module

module cc1_private_component_ext
    use cc1_private_component_def
    implicit none
    type, extends(cc1_pc_outer_t) :: cc1_pc_child_t
        integer :: c = 0
    end type
contains
    subroutine cc1_pc_ext_use()
        type(cc1_pc_child_t) :: y
        y%c = y%k
        y%hidden = 1  ! {Error} component 'hidden' of derived type 'cc1_pc_outer_t' is private and cannot be accessed outside module 'cc1_private_component_def'
    end subroutine
end module

subroutine cc1_private_component_use()
    use cc1_private_component_def
    use cc1_private_component_ext
    implicit none
    type(cc1_pc_t) :: x
    type(cc1_pc_outer_t) :: w
    type(cc1_pc_child_t) :: y
    print *, x%n  ! {Error} component 'n' of derived type 'cc1_pc_t' is private and cannot be accessed outside module 'cc1_private_component_def'
    x%n = 1  ! {Error} component 'n' of derived type 'cc1_pc_t' is private and cannot be accessed outside module 'cc1_private_component_def'
    print *, x%arr(1)  ! {Error} component 'arr' of derived type 'cc1_pc_t' is private and cannot be accessed outside module 'cc1_private_component_def'
    call x%pp()  ! {Error} component 'pp' of derived type 'cc1_pc_t' is private and cannot be accessed outside module 'cc1_private_component_def'
    print *, w%inner%n  ! {Error} component 'n' of derived type 'cc1_pc_t' is private and cannot be accessed outside module 'cc1_private_component_def'
    print *, y%hidden  ! {Error} component 'hidden' of derived type 'cc1_pc_outer_t' is private and cannot be accessed outside module 'cc1_private_component_def'
    print *, y%cc1_pc_outer_t%hidden  ! {Error} component 'hidden' of derived type 'cc1_pc_outer_t' is private and cannot be accessed outside module 'cc1_private_component_def'
    print *, x%pub, w%k, w%inner%pub, y%c, y%cc1_pc_outer_t%k
end subroutine

! A structure constructor outside the module that defines a type must not
! give a value to a private component of it, positionally or by keyword, nor
! to an inherited one (C7107, #16102).
module cc1_private_ctor_ext
    use cc1_private_component_def
    implicit none
    type, extends(cc1_pc_outer_t) :: cc1_pc_ctor_child_t
        integer :: c = 0
    end type
contains
    subroutine cc1_private_ctor_ext_use()
        type(cc1_pc_ctor_child_t) :: y
        y = cc1_pc_ctor_child_t(inner=cc1_pc_t(), hidden=1, c=2)  ! {Error} component 'hidden' of derived type 'cc1_pc_outer_t' is private and cannot be accessed outside module 'cc1_private_component_def'
        y = cc1_pc_ctor_child_t(1, cc1_pc_t(), 2, 3)  ! {Error} component 'hidden' of derived type 'cc1_pc_outer_t' is private and cannot be accessed outside module 'cc1_private_component_def'
        y = cc1_pc_ctor_child_t(k=1, inner=cc1_pc_t(), c=2)
    end subroutine
end module

subroutine cc1_private_ctor_use()
    use cc1_private_component_def
    implicit none
    type(cc1_pc_t) :: x
    type(cc1_pc_outer_t) :: w
    x = cc1_pc_t(5)  ! {Error} component 'n' of derived type 'cc1_pc_t' is private and cannot be accessed outside module 'cc1_private_component_def'
    x = cc1_pc_t(pub=2, n=5)  ! {Error} component 'n' of derived type 'cc1_pc_t' is private and cannot be accessed outside module 'cc1_private_component_def'
    w = cc1_pc_outer_t(1, cc1_pc_t(), 2)  ! {Error} component 'hidden' of derived type 'cc1_pc_outer_t' is private and cannot be accessed outside module 'cc1_private_component_def'
    x = cc1_pc_t()
    x = cc1_pc_t(pub=2)
    w = cc1_pc_outer_t(k=1, inner=cc1_pc_t(pub=3))
    print *, x%pub, w%k
end subroutine

! A positional first argument that is not a whole parent gives the first
! component, here the single, private component of the parent (C7107, #16102).
module cc1_private_one_def
    implicit none
    type :: cc1_po_t
        private
        integer :: s = 1
    end type
end module

subroutine cc1_private_one_use()
    use cc1_private_one_def
    implicit none
    type, extends(cc1_po_t) :: cc1_po_kid_t
        integer :: k = 0
    end type
    type(cc1_po_kid_t) :: x
    x = cc1_po_kid_t(8, 3)  ! {Error} component 's' of derived type 'cc1_po_t' is private and cannot be accessed outside module 'cc1_private_one_def'
    x = cc1_po_kid_t(k=3)
    print *, x%k
end subroutine

! The passed object of a type-bound call whose passed-object dummy has
! INTENT(OUT) or INTENT(INOUT) must be definable.
module cc1_tbp_definable_m
    implicit none
    type :: cc1_tbp_def_t
        integer :: k = 0
    contains
        procedure :: bump => cc1_tbp_def_bump
        procedure :: bump_fn => cc1_tbp_def_bump_fn
        procedure, nopass :: np => cc1_tbp_def_nopass
    end type
    type :: cc1_tbp_ptr_holder_t
        type(cc1_tbp_def_t), pointer :: p => null()
    end type
contains
    subroutine cc1_tbp_def_bump(self)
        class(cc1_tbp_def_t), intent(inout) :: self
        self%k = self%k + 1
    end subroutine
    integer function cc1_tbp_def_bump_fn(self) result(r)
        class(cc1_tbp_def_t), intent(inout) :: self
        self%k = self%k + 1
        r = self%k
    end function
    subroutine cc1_tbp_def_nopass()
    end subroutine
    subroutine cc1_tbp_def_use_in(x, h)
        type(cc1_tbp_def_t), intent(in) :: x
        type(cc1_tbp_ptr_holder_t), intent(in) :: h
        integer :: r
        call x%bump()  ! {Error} Argument `x` with intent(in) passed to a dummy argument with modifying intent
        r = x%bump_fn()  ! {Error} Argument `x` with intent(in) passed to a dummy argument with modifying intent
        call h%p%bump()
        call x%np()
    end subroutine
    subroutine cc1_tbp_def_const()
        type(cc1_tbp_def_t), parameter :: c = cc1_tbp_def_t(1)
        integer :: r
        call c%bump()  ! {Error} Non-variable expression in variable definition context (actual argument to INTENT = OUT/INOUT)
        r = c%bump_fn()  ! {Error} Non-variable expression in variable definition context (actual argument to INTENT = OUT/INOUT)
        call c%np()
        associate (a => cc1_tbp_def_t(2))
            call a%bump()  ! {Error} Non-variable expression in variable definition context (actual argument to INTENT = OUT/INOUT)
        end associate
    end subroutine
end module

! The actual argument of a nonpointer, nonallocatable INTENT(OUT) or
! INTENT(INOUT) array dummy must be definable, and an array section with a
! vector subscript is not definable (#14439).
subroutine cc1_array_actual_definable(x, p)
    implicit none
    integer, intent(in) :: x(5)
    integer, intent(in), pointer :: p(:)
    integer :: a(5), idx(3), r
    integer, parameter :: c(3) = [10, 20, 30]
    a = [1, 2, 3, 4, 5]
    idx = [5, 3, 1]
    call cc1_arr_inout(a(1:3))
    call cc1_arr_inout(p(1:2))
    call cc1_arr_inout(a(idx))  ! {Error} an array section with a vector subscript is not definable, so it cannot be the actual argument of the intent(inout) dummy argument 'v'
    call cc1_arr_size(a([2, 4]))  ! {Error} an array section with a vector subscript is not definable, so it cannot be the actual argument of the intent(inout) dummy argument 'v'
    call cc1_arr_explicit(2, a([1, 3]))  ! {Error} an array section with a vector subscript is not definable, so it cannot be the actual argument of the intent(inout) dummy argument 'v'
    call cc1_arr_out(a(idx))  ! {Error} an array section with a vector subscript is not definable, so it cannot be the actual argument of the intent(out) dummy argument 'v'
    r = cc1_arr_fn(a(idx))  ! {Error} an array section with a vector subscript is not definable, so it cannot be the actual argument of the intent(inout) dummy argument 'v'
    call cc1_arr_inout(x(1:2))  ! {Error} Argument `x` with intent(in) passed to a dummy argument with modifying intent
    call cc1_arr_out_explicit(2, c(1:2))  ! {Error} Non-variable expression in variable definition context (actual argument to INTENT = OUT/INOUT)
contains
    subroutine cc1_arr_inout(v)
        integer, intent(inout) :: v(:)
        v = v + 1
    end subroutine
    subroutine cc1_arr_size(v)
        integer, intent(inout) :: v(*)
        v(1) = v(1) + 1
    end subroutine
    subroutine cc1_arr_explicit(n, v)
        integer, intent(in) :: n
        integer, intent(inout) :: v(n)
        v = v + 1
    end subroutine
    subroutine cc1_arr_out(v)
        integer, intent(out) :: v(:)
        v = 0
    end subroutine
    subroutine cc1_arr_out_explicit(n, v)
        integer, intent(in) :: n
        integer, intent(out) :: v(n)
        v = 0
    end subroutine
    integer function cc1_arr_fn(v) result(res)
        integer, intent(inout) :: v(:)
        v = v + 1
        res = v(1)
    end function
end subroutine

! An associate name whose selector is an expression rather than a variable is
! not definable (F2018 11.1.3.3) and cannot be associated with a defining
! array dummy argument or passed-object dummy argument.
module cc1_expr_assoc_definable_m
    implicit none
    type :: cc1_ea_t
        integer :: k = 0
    contains
        procedure :: bump => cc1_ea_t_bump
    end type
contains
    subroutine cc1_ea_t_bump(self)
        class(cc1_ea_t), intent(inout) :: self
        self%k = self%k + 1
    end subroutine
    function cc1_ea_make_t() result(r)
        type(cc1_ea_t) :: r
        r = cc1_ea_t(1)
    end function
    subroutine cc1_ea_bump(v)
        integer, intent(inout) :: v(:)
        v = v + 1
    end subroutine
    function cc1_ea_make_arr() result(r)
        integer :: r(3)
        r = [1, 2, 3]
    end function
    subroutine cc1_expr_assoc_definable()
        integer :: b(3)
        type(cc1_ea_t) :: obj, arr(2)
        b = [1, 2, 3]
        obj = cc1_ea_t(1)
        arr = [cc1_ea_t(1), cc1_ea_t(2)]
        associate (v => b)
            call cc1_ea_bump(v)
        end associate
        associate (s => arr(:)%k)
            call cc1_ea_bump(s)
        end associate
        associate (x => b + 1)
            call cc1_ea_bump(x)  ! {Error} the associate name 'x' is associated with an expression, not a variable, so it cannot be the actual argument of the intent(inout) dummy argument 'v'
            call cc1_ea_bump(x(1:2))  ! {Error} the associate name 'x' is associated with an expression, not a variable, so it cannot be the actual argument of the intent(inout) dummy argument 'v'
        end associate
        associate (y => (b))
            call cc1_ea_bump(y)  ! {Error} the associate name 'y' is associated with an expression, not a variable, so it cannot be the actual argument of the intent(inout) dummy argument 'v'
            associate (z => y)
                call cc1_ea_bump(z)  ! {Error} the associate name 'z' is associated with an expression, not a variable, so it cannot be the actual argument of the intent(inout) dummy argument 'v'
            end associate
        end associate
        associate (w => cc1_ea_make_arr())
            call cc1_ea_bump(w)  ! {Error} the associate name 'w' is associated with an expression, not a variable, so it cannot be the actual argument of the intent(inout) dummy argument 'v'
        end associate
        associate (o => (obj))
            call o%bump()  ! {Error} the associate name 'o' is associated with an expression, not a variable, so it cannot be the passed object of a type-bound call with an intent(inout) passed-object dummy argument
        end associate
        associate (o2 => cc1_ea_make_t())
            call o2%bump()  ! {Error} the associate name 'o2' is associated with an expression, not a variable, so it cannot be the passed object of a type-bound call with an intent(inout) passed-object dummy argument
        end associate
    end subroutine
    subroutine cc1_definable_pointer_and_complex_parts(hp)
        type :: cc1_dpc_holder_t
            integer, pointer :: ip(:) => null()
            complex, pointer :: zp(:) => null()
        end type
        type(cc1_dpc_holder_t), intent(in) :: hp
        type(cc1_dpc_holder_t) :: h
        integer, target :: a(3)
        complex, target :: z(3)
        integer :: idx(2)
        a = [1, 2, 3]
        z = [(1.0, 2.0), (3.0, 4.0), (5.0, 6.0)]
        idx = [1, 3]
        h%ip => a
        h%zp => z
        ! A pointer component target is definable even through an intent(in)
        ! base or an expression associate name, including complex parts.
        call cc1_dpc_real_inout(hp%zp%re)
        associate (eh => (h))
            associate (q => eh%ip)
                call cc1_ea_bump(q)
            end associate
            call cc1_dpc_real_inout(eh%zp%re)
        end associate
        ! A complex part of a vector-subscripted array section is not definable.
        call cc1_dpc_real_inout(z(idx)%re)  ! {Error} an array section with a vector subscript is not definable, so it cannot be the actual argument of the intent(inout) dummy argument 'v'
    contains
        subroutine cc1_dpc_real_inout(v)
            real, intent(inout) :: v(:)
            v = v + 1.0
        end subroutine
    end subroutine
end module

! The initial target of a derived-type pointer must be a TARGET designator
! with constant subscripts and no vector subscript, of the same rank and type.
module cc1_pointer_init_target
implicit none
type :: cc1_pit_t
    integer :: v
end type
type :: cc1_pit_u
    integer :: v
end type
integer :: cc1_pit_n = 2
type(cc1_pit_t) :: cc1_pit_g0(3)
type(cc1_pit_t), target :: cc1_pit_g(3)
type(cc1_pit_u), target :: cc1_pit_gu(3)
type(cc1_pit_t), pointer :: cc1_pit_q1 => cc1_pit_g0(2)  ! {Error} pointer initialization target `cc1_pit_g0` must have the `target` attribute
type(cc1_pit_t), pointer :: cc1_pit_q2 => cc1_pit_g(cc1_pit_n)  ! {Error} every subscript of the pointer initialization target of `cc1_pit_q2` must be a constant expression
type(cc1_pit_t), pointer :: cc1_pit_q3(:) => cc1_pit_g([1,2])  ! {Error} the pointer initialization target of `cc1_pit_q3` must not have a vector subscript
type(cc1_pit_t), pointer :: cc1_pit_q4 => cc1_pit_g(1:2)  ! {Error} rank mismatch in pointer initialization of `cc1_pit_q4`
type(cc1_pit_t), pointer :: cc1_pit_q5 => cc1_pit_gu(2)  ! {Error} type mismatch in pointer initialization of `cc1_pit_q5`
end module cc1_pointer_init_target

! An array constructor value that is a structure constructor of another
! derived type, or of an extension of the type-spec's type, must be
! diagnosed (C7122, #16106).
subroutine cc1_ac_struct_ctor_type_spec()
    implicit none
    type :: cc1_acsc_a
        integer :: i = 1
    end type
    type :: cc1_acsc_b
        real :: r = 2
    end type
    type, extends(cc1_acsc_a) :: cc1_acsc_c
    end type
    type(cc1_acsc_a), allocatable :: cc1_acsc_x(:)
    cc1_acsc_x = [cc1_acsc_a :: cc1_acsc_b()]  ! {Error} an array constructor value must be of the derived type that the type-spec specifies
    cc1_acsc_x = [cc1_acsc_a :: cc1_acsc_c()]  ! {Error} an array constructor value must be of the derived type that the type-spec specifies
end subroutine

! An entity shall not be explicitly given an access-spec more than once in a
! scoping unit (C815), whether by access statements or in its declaration
! (#16884).
module access_spec_twice_1
    implicit none
    private
    public :: access_twice_t
    type, public :: access_twice_t  ! {Error} access-spec for 'access_twice_t' was already specified
        integer :: i = 1
    end type
    type, public :: access_twice_u
        integer :: i = 3
    end type
    public :: access_twice_u  ! {Error} access-spec for 'access_twice_u' was already specified
    public :: access_twice_x
    integer, public :: access_twice_x = 2  ! {Error} access-spec for 'access_twice_x' was already specified
    public :: access_twice_a
    public :: access_twice_a  ! {Error} access-spec for 'access_twice_a' was already specified
    public :: access_twice_b, access_twice_b  ! {Error} access-spec for 'access_twice_b' was already specified
    public :: access_twice_c
    private :: access_twice_c  ! {Error} access-spec for 'access_twice_c' was already specified
    public :: operator(+)
    public :: operator(+)  ! {Error} access-spec for 'operator(+)' was already specified
    public :: assignment(=)
    public :: assignment(=)  ! {Error} access-spec for 'assignment(=)' was already specified
    public :: operator(.twice.)
    public :: operator(.twice.)  ! {Error} access-spec for 'operator(.twice.)' was already specified
    public :: write(formatted), write(unformatted)
    public :: write(formatted)  ! {Error} access-spec for 'write(formatted)' was already specified
    integer :: access_twice_a, access_twice_b, access_twice_c
    interface operator(+)
        module procedure access_twice_add
    end interface
contains
    integer function access_twice_add(x, y)
        type(access_twice_t), intent(in) :: x, y
        access_twice_add = x%i + y%i
    end function
end module

! Missing USE ONLY symbol from intrinsic IEEE modules names the module as written.
module cc1_ieee_use_only
    use, intrinsic :: ieee_arithmetic, only: no_such_name  ! {Error} The symbol 'no_such_name' not found in the module 'ieee_arithmetic'
    use, intrinsic :: ieee_exceptions, only: no_such_exc  ! {Error} The symbol 'no_such_exc' not found in the module 'ieee_exceptions'
    implicit none
end module cc1_ieee_use_only

! The parent component of an extended type has the accessibility of the parent
! type (F2018 7.5.7.2), so a structure constructor outside the module that
! defines the extended type must not give a value to a private parent
! component, by keyword or positionally (F2018 C7107).
module cc1_private_parent_def
    implicit none
    private
    public :: cc1_pp_child_t, cc1_pp_hidden_var, cc1_pp_sub_ok
    type :: cc1_pp_hidden_t
        integer :: h = 0
    end type
    type, extends(cc1_pp_hidden_t) :: cc1_pp_child_t
        integer :: c = 0
    end type
    type(cc1_pp_hidden_t) :: cc1_pp_hidden_var
    interface
        module subroutine cc1_pp_sub_ok(ch)
            type(cc1_pp_child_t), intent(out) :: ch
        end subroutine
    end interface
contains
    subroutine cc1_pp_in_module(ch)
        type(cc1_pp_child_t), intent(out) :: ch
        ch = cc1_pp_child_t(cc1_pp_hidden_t=cc1_pp_hidden_var, c=1)
        ch = cc1_pp_child_t(cc1_pp_hidden_var, 1)
    end subroutine
end module

submodule (cc1_private_parent_def) cc1_private_parent_sub
    implicit none
contains
    module subroutine cc1_pp_sub_ok(ch)
        type(cc1_pp_child_t), intent(out) :: ch
        ch = cc1_pp_child_t(cc1_pp_hidden_t=cc1_pp_hidden_var, c=2)
    end subroutine
end submodule

module cc1_private_parent_ext
    use cc1_private_parent_def
    implicit none
    type, extends(cc1_pp_child_t) :: cc1_pp_grandchild_t
        integer :: g = 0
    end type
contains
    subroutine cc1_pp_ext_use()
        type(cc1_pp_grandchild_t) :: gc
        gc = cc1_pp_grandchild_t(cc1_pp_hidden_t=cc1_pp_hidden_var, c=1, g=2)  ! {Error} parent component 'cc1_pp_hidden_t' of derived type 'cc1_pp_child_t' is private and cannot be accessed outside module 'cc1_private_parent_def'
        gc = cc1_pp_grandchild_t(cc1_pp_hidden_var, 1, 2)  ! {Error} parent component 'cc1_pp_hidden_t' of derived type 'cc1_pp_child_t' is private and cannot be accessed outside module 'cc1_private_parent_def'
        gc = cc1_pp_grandchild_t(c=1, g=2)
    end subroutine
end module

subroutine cc1_private_parent_use()
    use cc1_private_parent_def
    implicit none
    type(cc1_pp_child_t) :: ch
    ch = cc1_pp_child_t(cc1_pp_hidden_t=cc1_pp_hidden_var, c=1)  ! {Error} parent component 'cc1_pp_hidden_t' of derived type 'cc1_pp_child_t' is private and cannot be accessed outside module 'cc1_private_parent_def'
    ch = cc1_pp_child_t(cc1_pp_hidden_var, 1)  ! {Error} parent component 'cc1_pp_hidden_t' of derived type 'cc1_pp_child_t' is private and cannot be accessed outside module 'cc1_private_parent_def'
    ch = cc1_pp_child_t(c=1)
end subroutine

! Derived type declaration conflicting with an existing declaration.
module cc1_derived_type_conflict
    implicit none
    integer :: cc1_dt_var
    type :: cc1_dt_var
        integer :: a
    end type
    type :: cc1_dt_dup
        integer :: a
    end type
    type :: cc1_dt_dup
        integer :: b
    end type
end module cc1_derived_type_conflict

! Subroutine calls through procedure pointer components must be checked against
! the component's explicit interface, honoring PASS and NOPASS.
module cc1_proc_ptr_comp_call
implicit none
type :: cc1_ppc_t
    integer :: n = 0
    procedure(cc1_ppc_pass_iface), pointer, pass :: sp => null()
    procedure(cc1_ppc_nopass_iface), pointer, nopass :: np => null()
end type
abstract interface
    subroutine cc1_ppc_pass_iface(self, x)
        import :: cc1_ppc_t
        class(cc1_ppc_t), intent(inout) :: self
        integer, intent(in) :: x
    end subroutine
    subroutine cc1_ppc_nopass_iface(x)
        integer, intent(in) :: x
    end subroutine
end interface
contains
    subroutine cc1_ppc_test()
        type(cc1_ppc_t) :: obj
        call obj%sp(1.5)  ! {Error} Type mismatch in argument `x`: expected `integer(4)` but got `real(4)`
        call obj%np(1.5)  ! {Error} Type mismatch in argument `x`: expected `integer(4)` but got `real(4)`
    end subroutine
end module cc1_proc_ptr_comp_call

! GNU GETENV requires a scalar default-kind character NAME and a definable
! scalar default-kind character VALUE, warns as a GNU extension, and is impure.
! A user procedure named getenv shadows it.
subroutine cc1_getenv_subroutine_errors(cc1_ge_in)
    character(*), intent(in) :: cc1_ge_in
    character(100) :: cc1_ge_c, cc1_ge_arr(2)
    integer :: cc1_ge_i
    call getenv(cc1_ge_i, cc1_ge_c)  ! {Error} getenv name must be a scalar default-kind character
    call getenv(cc1_ge_arr, cc1_ge_c)  ! {Error} getenv name must be a scalar default-kind character
    call getenv('HOME', cc1_ge_i)  ! {Error} getenv value must be a scalar default-kind character output variable
    call getenv('HOME', cc1_ge_arr)  ! {Error} getenv value must be a scalar default-kind character output variable
    call getenv('HOME', 'xxx')  ! {Error} getenv value must be a scalar default-kind character output variable
    call getenv('HOME', cc1_ge_in)  ! {Error} getenv value must be a scalar default-kind character output variable
    call getenv('HOME')  ! {Error} Incorrect number of arguments passed to the 'getenv' intrinsic.
    call getenv('HOME', cc1_ge_c, cc1_ge_i)  ! {Error} Incorrect number of arguments passed to the 'getenv' intrinsic.
    call getenv(var='HOME', value=cc1_ge_c)  ! {Error} Unrecognized keyword argument var passed to getenv intrinsic.
end subroutine cc1_getenv_subroutine_errors

pure subroutine cc1_getenv_pure_subroutine(cc1_ge_c)
    character(*), intent(out) :: cc1_ge_c
    call getenv('HOME', cc1_ge_c)  ! {Error} Call to impure intrinsic subroutine is not allowed inside a PURE procedure
end subroutine cc1_getenv_pure_subroutine

subroutine cc1_getenv_user_shadow()
    character(4) :: cc1_ge_c
    call getenv('HOME', cc1_ge_c)
contains
    subroutine getenv(k, v)
        character(*), intent(in) :: k
        character(*), intent(out) :: v
        v = k
    end subroutine getenv
end subroutine cc1_getenv_user_shadow

! Semantic diagnostics for Fortran 2023 TOKENIZE intrinsic subroutine (#19471).
subroutine cc1_tokenize_errors(in_tok, in_first)
    implicit none
    character(:), allocatable, intent(in) :: in_tok(:)
    integer, allocatable, intent(in) :: in_first(:)
    character(:), allocatable :: tok(:), sep(:), tok2d(:,:)
    character(len=:, kind=4), allocatable :: tok4(:)
    character(len=1, kind=4) :: set4
    character(5), allocatable :: fixed_tok(:)
    character(5) :: non_alloc_tok(2)
    character(1) :: carr(2)
    integer, allocatable :: f(:), l(:), f2d(:,:)
    integer :: non_alloc_f(2)
    real, allocatable :: r(:)

    call tokenize("a", ",")  ! {Error} argument count < 3
    call tokenize("a", ",", tok, sep, sep)  ! {Error} argument count > 4
    call tokenize("a", ",", foo=tok)  ! {Error} unrecognized keyword
    call tokenize("a", ",", tokens=tok, first=f)  ! {Error} mixing form 1 and form 2
    call tokenize("a", ",", first=f, separator=sep)  ! {Error} mixing form 1 and form 2
    call tokenize("a", ",", separator=sep)  ! {Error} missing tokens
    call tokenize("a", ",", first=f)  ! {Error} missing last
    call tokenize(1, ",", tok)  ! {Error} string not character
    call tokenize(carr, ",", tok)  ! {Error} string not scalar
    call tokenize("a", 1, tok)  ! {Error} set not character
    call tokenize("a", carr, tok)  ! {Error} set not scalar
    call tokenize("a", ",", non_alloc_tok)  ! {Error} tokens not allocatable
    call tokenize("a", ",", fixed_tok)  ! {Error} tokens not deferred length
    call tokenize("a", ",", tok2d)  ! {Error} tokens wrong rank
    call tokenize("a", ",", in_tok)  ! {Error} tokens not definable
    call tokenize("a", ",", tok, fixed_tok)  ! {Error} separator not deferred length
    call tokenize("a", ",", tok, f)  ! {Error} separator not character
    call tokenize("a", ",", r)  ! {Error} tokens not character
    call tokenize("a", ",", non_alloc_f, l)  ! {Error} first not allocatable
    call tokenize("a", ",", f2d, l)  ! {Error} first wrong rank
    call tokenize("a", ",", in_first, l)  ! {Error} first not definable
    call tokenize("a", ",", f, tok)  ! {Error} last not integer
    call tokenize("a", set4, tok)  ! {Error} set kind mismatch
    call tokenize("a", ",", tok4)  ! {Error} tokens kind mismatch
end subroutine

module cc1_tokenize_pure_mod
    implicit none
contains
    impure function cc1_tok_impure_str() result(s)
        character(len=3) :: s
        print *, "impure"
        s = "a,b"
    end function

    impure function cc1_tok_impure_set() result(s)
        character(len=1) :: s
        print *, "impure"
        s = ","
    end function

    pure subroutine cc1_tok_pure_impure_string(tok)
        character(:), allocatable, intent(out) :: tok(:)
        call tokenize(cc1_tok_impure_str(), ",", tok)  ! {Error} Call to impure procedure 'cc1_tok_impure_str' is not allowed inside a PURE procedure
    end subroutine

    pure subroutine cc1_tok_pure_impure_set(first, last)
        integer, allocatable, intent(out) :: first(:), last(:)
        call tokenize("a,b", cc1_tok_impure_set(), first, last)  ! {Error} Call to impure procedure 'cc1_tok_impure_set' is not allowed inside a PURE procedure
    end subroutine
end module cc1_tokenize_pure_mod

! The arguments of `c_associated` are scalars of type(c_ptr) or
! type(c_funptr), both of the same type; `null()` is not one of them.
subroutine cc1_c_associated_invalid_arguments()
    use iso_c_binding, only: c_ptr, c_funptr, c_associated
    implicit none
    real, target :: cc1_ca_x
    type(c_ptr) :: cc1_ca_p
    type(c_funptr) :: cc1_ca_f
    print *, c_associated(cc1_ca_x)  ! {Error} the 'c_ptr_1' argument of 'c_associated' must be a scalar of type(c_ptr) or type(c_funptr), found real(4)
    print *, c_associated(cc1_ca_p, cc1_ca_f)  ! {Error} the 'c_ptr_2' argument of 'c_associated' must be a scalar of the type of 'c_ptr_1', type(c_ptr), found type(c_funptr)
    print *, c_associated(cc1_ca_p, cc1_ca_x)  ! {Error} the 'c_ptr_2' argument of 'c_associated' must be a scalar of the type of 'c_ptr_1', type(c_ptr), found real(4)
    print *, c_associated(cc1_ca_p, null())  ! {Error} NULL() is not permitted as the C_PTR_2= argument to 'c_associated'
end subroutine

! A name in a PUBLIC or PRIVATE statement must be an entity of the module (#17799).
module cc1_access_stmt_used_m
    implicit none
    integer :: cc1_asu_x = 1
end module

module cc1_access_stmt_undeclared_m
    use cc1_access_stmt_used_m
    implicit none
    private
    public :: cc1_asu_missing  ! {Error} 'cc1_asu_missing' in a public statement is not declared in module 'cc1_access_stmt_undeclared_m'
    public :: cc1_asu_sub
    public :: cc1_access_stmt_used_m  ! {Error} 'cc1_access_stmt_used_m' in a public statement is not declared in module 'cc1_access_stmt_undeclared_m'
    public :: assign  ! {Error} 'assign' in a public statement is not declared in module 'cc1_access_stmt_undeclared_m'
    private :: cc1_asu_also_missing  ! {Error} 'cc1_asu_also_missing' in a private statement is not declared in module 'cc1_access_stmt_undeclared_m'
    type :: cc1_asu_t
        integer :: v = 0
    end type
    interface assignment(=)
        module procedure cc1_asu_assign
    end interface
contains
    subroutine cc1_asu_sub()
    end subroutine
    subroutine cc1_asu_assign(a, b)
        type(cc1_asu_t), intent(out) :: a
        integer, intent(in) :: b
        a%v = b
    end subroutine
end module

! Equivalencing local variables with multiple members of a common block is
! rejected when offsets contradict the block's layout, when two different
! common blocks are associated, or when the block is extended before its first
! storage unit (#19481).
subroutine cc1_equivalence_common_inconsistent()
    real :: a, b, c, n(3)
    common /cc1_eq_inc/ a, b, c
    equivalence (a, n(1)), (c, n(2))  ! {Error} equivalence between two common block variables is not allowed
end subroutine

subroutine cc1_equivalence_two_different_commons()
    real :: a, b, n(2)
    common /cc1_eq_d1/ a
    common /cc1_eq_d2/ b
    equivalence (a, n(1)), (b, n(2))  ! {Error} equivalence between two common block variables is not allowed
end subroutine

subroutine cc1_equivalence_common_same_var_conflict()
    real :: a, x(2)
    common /cc1_eq_same/ a
    equivalence (a, x(1), x(2))  ! {Error} equivalence between two common block variables is not allowed
end subroutine

subroutine cc1_equivalence_common_before_start_second_member()
    real :: a, b, arr(3)
    common /cc1_eq_pre/ a, b
    equivalence (b, arr(3))  ! {Error} EQUIVALENCE cannot extend common block /cc1_eq_pre/ before its first storage unit
end subroutine

subroutine cc1_equivalence_common_after_pointer_inconsistent()
    real, pointer :: ptr
    real :: x(2), y(2), xy(4)
    common /cc1_eq_ptr_inc/ ptr, x, y
    equivalence (xy(1), x(1)), (xy(4), y(1))  ! {Error} equivalence between two common block variables is not allowed
end subroutine

subroutine cc1_equivalence_common_after_pointer_higher_align()
    real, pointer :: ptr
    integer(4) :: a
    integer(8) :: d
    integer(4) :: arr(4)
    common /cc1_eq_ptr_align/ ptr, a, d
    equivalence (arr(1), a), (arr(3), d)  ! {Error} equivalence between two common block variables is not allowed
end subroutine

subroutine cc1_equivalence_common_unaligned_complex()
    real(4) :: a
    complex(8) :: z
    common /cc1_eq_cmplx/ a, z
    real(4) :: arr(5)
    equivalence (a, arr(1)), (z, arr(2))  ! {Error} equivalence between two common block variables is not allowed
end subroutine

subroutine cc1_equivalence_common_c_ptr()
    use iso_c_binding, only: c_ptr
    type(c_ptr) :: p1
    integer(4) :: a, arr(4)
    common /cc1_eq_cptr/ p1, a
    equivalence (arr(1), p1), (arr(3), a)  ! {Error} equivalence between two common block variables is not allowed
end subroutine

subroutine cc1_equivalence_common_empty_struct()
    type :: cc1_empty_t
        sequence
    end type
    type(cc1_empty_t) :: e
    integer(1) :: a, b, arr(2)
    common /cc1_eq_empty/ e, a, b
    equivalence (arr(1), e), (arr(2), a)  ! {Error} equivalence between two common block variables is not allowed
end subroutine

subroutine cc1_equivalence_common_zero_len_char_struct()
    type :: cc1_zc_t
        sequence
        character(len=0) :: c
        integer(1) :: k
    end type
    type(cc1_zc_t) :: u
    integer(1) :: a, b, arr(2)
    common /cc1_eq_zc/ u, a, b
    equivalence (arr(1), u), (arr(2), a)  ! {Error} equivalence between two common block variables is not allowed
end subroutine

subroutine cc1_equivalence_common_ptr_comp_struct()
    type :: cc1_sp_t
        sequence
        character(len=4), pointer :: s
    end type
    type(cc1_sp_t) :: u
    integer(8) :: x, y, arr(3)
    common /cc1_eq_sp/ u, x, y
    equivalence (arr(1), u), (arr(2), x)  ! {Error} equivalence between two common block variables is not allowed
end subroutine

! A generic of ieee_arithmetic without a specific procedure for the type of
! its argument is accessible, so the error is about the arguments (#15388).
subroutine cc1_ieee_generic_no_specific()
    use, intrinsic :: ieee_arithmetic, only: ieee_logb
    integer :: cc1_igns_x
    cc1_igns_x = 1
    print *, ieee_logb(cc1_igns_x)  ! {Error} no specific procedure of the generic 'ieee_logb' matches the arguments
end subroutine

subroutine cc1_change_team_branches()
    use iso_fortran_env, only: team_type
    implicit none
    type(team_type) :: t
    integer :: i
    form team (1, t)
    change team (t)
        return  ! {Error} `return` statement is not allowed in a `change team` construct
    end team
    cc1_ct_outer: do i = 1, 2
        change team (t)
            exit cc1_ct_outer  ! {Error} `exit` from a construct outside of a `change team` construct is not allowed
        end team
    end do cc1_ct_outer
    do i = 1, 2
        change team (t)
            cycle  ! {Error} `cycle` of a loop outside of a `change team` construct is not allowed
        end team
    end do
    change team (t)
        go to 10  ! {Error} branch to label 10 outside of a `change team` construct is not allowed
    end team
10  continue
    go to 30  ! {Error} branch to label 30 enters a CHANGE TEAM construct from outside it
    change team (t)
30      continue
    end team
40  change team (t)
        go to 40  ! {Error} branch to label 40 outside of a `change team` construct is not allowed
    end team
    cc1_ct_named: change team (t)
        change team (t)
            exit cc1_ct_named  ! {Error} `exit` from a construct outside of a `change team` construct is not allowed
        end team
    end team cc1_ct_named
end subroutine cc1_change_team_branches

! Associate names with nondefinable selectors (INTENT(IN), expression,
! parenthesized, vector subscript, constant) cannot appear in variable
! definition contexts (assignment or I/O).
subroutine cc1_associate_readonly_io_assign(b, x, s, flag)
    implicit none
    type :: cc1_ar_box
        integer :: n
        logical :: flag
        character(80) :: text
    end type
    type(cc1_ar_box), intent(in) :: b
    integer, intent(in) :: x
    character(80), intent(in) :: s
    logical, intent(in) :: flag
    integer :: item
    associate (an => b%n, ax => x, as => s, af => flag, ab => b)
        an = 1
        ax = 2
        ab%n = 3
        inquire(iolength=an) 7
        inquire(unit=20, number=an)
        inquire(unit=20, opened=af)
        inquire(unit=20, name=as)
        inquire(unit=20, name=as(1:10))
        inquire(unit=20, iomsg=as)
        open(newunit=an, status="scratch")
        open(unit=20, iostat=an)
        open(unit=20, iomsg=as)
        close(20, iostat=an)
        close(20, iomsg=as)
        rewind(20, iostat=an)
        rewind(20, iomsg=as)
        backspace(20, iostat=an)
        backspace(20, iomsg=as)
        endfile(20, iostat=an)
        endfile(20, iomsg=as)
        flush(20, iostat=an)
        flush(20, iomsg=as)
        read(20, "(i1)", advance="no", size=an) item
        read(20, *, iostat=an) item
        read(20, *, iomsg=as) item
        read(20, *) an
        write(20, *, iostat=an) item
        write(20, *, iomsg=as) item
        write(as(1:10), "(i1)") item
        write(20, *) (item, an=1,2)
        inquire(iolength=item) (item, an=1,2)
        print *, (item, an=1,2)
    end associate
end subroutine

subroutine cc1_associate_nondefinable_expr(x)
    implicit none
    integer, intent(inout) :: x
    integer :: arr(3)
    integer, parameter :: c = 5
    arr = [1, 2, 3]
    associate (e => x + 1, p => (x), v => arr([1, 3]), ac => c)
        e = 1
        p = 2
        v = 0
        read(20, *) e
        inquire(iolength=p) 7
        read(20, *) ac
        open(newunit=ac, status="scratch")
    end associate
end subroutine

! Character type mismatch diagnostics include kind= for non-default kinds.
subroutine cc1_character_kind_in_diagnostic(n, ta)
    implicit none
    integer, intent(in) :: n
    character(len=*, kind=4), target, intent(in) :: ta
    character(len=3, kind=4), target :: t3
    character(len=3, kind=1), pointer :: p3
    character(len=n, kind=4), target :: tn
    character(len=:, kind=1), pointer :: pd
    p3 => t3  ! {Error} type mismatch (character(len=3) and character(len=3, kind=4))
    pd => tn  ! {Error} type mismatch (character(len=:) and character(kind=4))
    pd => ta  ! {Error} type mismatch (character(len=:) and character(len=*, kind=4))
end subroutine

! A parenthesized designator is an expression, not a variable, so it cannot be
! passed to an intent(out) or intent(inout) dummy argument (Related: #15660).
subroutine cc1_parenthesized_designator_definable()
    type :: cc1_pd_t
        integer :: v = 1
    end type
    integer :: x, i, y, a(3)
    type(cc1_pd_t) :: o
    character(len=4) :: s
    x = 1
    i = 2
    a = [1, 2, 3]
    s = "abcd"
    ! Valid controls: intent(in), parenthesized subscript, mixed args.
    call cc1_pd_in((x))
    call cc1_pd_inout(a((i)))
    call cc1_pd_two((x), x)
    ! Invalid: parenthesized designators passed to intent(out)/intent(inout).
    call cc1_pd_inout((x))  ! {Error} Non-variable expression in variable definition context
    call cc1_pd_out((x))  ! {Error} Non-variable expression in variable definition context
    y = cc1_pd_fn((x))  ! {Error} Non-variable expression in variable definition context
    call cc1_pd_inout((a(1)))  ! {Error} Non-variable expression in variable definition context
    call cc1_pd_inout((o%v))  ! {Error} Non-variable expression in variable definition context
    call cc1_pd_arr((a))  ! {Error} Non-variable expression in variable definition context
    call cc1_pd_arr((a(1:2)))  ! {Error} Non-variable expression in variable definition context
    call cc1_pd_str((s))  ! {Error} Non-variable expression in variable definition context
    call cc1_pd_str((s(1:2)))  ! {Error} Non-variable expression in variable definition context
contains
    subroutine cc1_pd_in(v)
        integer, intent(in) :: v
        print *, v
    end subroutine
    subroutine cc1_pd_inout(v)
        integer, intent(inout) :: v
        v = v + 1
    end subroutine
    subroutine cc1_pd_out(v)
        integer, intent(out) :: v
        v = 2
    end subroutine
    subroutine cc1_pd_two(v_in, v_inout)
        integer, intent(in) :: v_in
        integer, intent(inout) :: v_inout
        v_inout = v_inout + v_in
    end subroutine
    integer function cc1_pd_fn(v)
        integer, intent(inout) :: v
        v = v + 1
        cc1_pd_fn = v
    end function
    subroutine cc1_pd_arr(v)
        integer, intent(inout) :: v(:)
        v = v + 1
    end subroutine
    subroutine cc1_pd_str(v)
        character(len=*), intent(inout) :: v
        v = "ef"
    end subroutine
end subroutine

subroutine cc1_entry_unit_abort(x)
    integer :: x
    x = "bad_in_entry_sub"  ! {Error} Type mismatch in assignment, the types must be compatible
entry cc1_entry_unit_abort_alt(x)
    x = 1
end subroutine cc1_entry_unit_abort

subroutine cc1_unit_after_abandoned()
    integer :: y
    y = "bad_in_following_sub"  ! {Error} Type mismatch in assignment, the types must be compatible
end subroutine cc1_unit_after_abandoned

subroutine cc1_cmplx_invalid_arg_types()
    character :: c
    logical :: l
    complex :: z
    print *, cmplx(c)        ! {Error} the first argument of 'cmplx' must be integer, real or complex
    print *, cmplx(l)        ! {Error} the first argument of 'cmplx' must be integer, real or complex
    print *, cmplx('a')      ! {Error} the first argument of 'cmplx' must be integer, real or complex
    print *, cmplx(.true.)   ! {Error} the first argument of 'cmplx' must be integer, real or complex
    print *, cmplx(1.0, c)   ! {Error} the second argument of 'cmplx' must be integer or real
    print *, cmplx(1.0, l)   ! {Error} the second argument of 'cmplx' must be integer or real
    print *, cmplx(1.0, 'b') ! {Error} the second argument of 'cmplx' must be integer or real
    print *, cmplx(1.0, z)   ! {Error} the second argument of 'cmplx' must be integer or real
end subroutine

! Overriding type-bound procedures must agree with the overridden binding on
! the VALUE attribute of corresponding dummy arguments (F2018 7.5.7.3).
module cc1_override_value_attr_m
    implicit none
    type :: base_ref
    contains
        procedure :: f => base_ref_f
    end type
    type, extends(base_ref) :: child_add_val
    contains
        procedure :: f => child_add_val_f  ! {Error} Type bound procedure 'f' of 'child_add_val' overriding the binding of the same name in 'base_ref', argument 2 'x', must agree with 'x' on the VALUE attribute
    end type
    type :: base_val
    contains
        procedure :: f => base_val_f
    end type
    type, extends(base_val) :: child_drop_val
    contains
        procedure :: f => child_drop_val_f  ! {Error} Type bound procedure 'f' of 'child_drop_val' overriding the binding of the same name in 'base_val', argument 2 'x', must agree with 'x' on the VALUE attribute
    end type
    type, extends(base_val) :: child_keep_val
    contains
        procedure :: f => child_keep_val_f
    end type
contains
    integer function base_ref_f(self, x)
        class(base_ref), intent(in) :: self
        integer, intent(in) :: x
        base_ref_f = x
    end function
    integer function child_add_val_f(self, x)
        class(child_add_val), intent(in) :: self
        integer, intent(in), value :: x
        child_add_val_f = x
    end function
    integer function base_val_f(self, x)
        class(base_val), intent(in) :: self
        integer, intent(in), value :: x
        base_val_f = x
    end function
    integer function child_drop_val_f(self, x)
        class(child_drop_val), intent(in) :: self
        integer, intent(in) :: x
        child_drop_val_f = x
    end function
    integer function child_keep_val_f(self, x)
        class(child_keep_val), intent(in) :: self
        integer, intent(in), value :: x
        child_keep_val_f = x
    end function
end module

module cc1_associate_not_allocatable_m
contains
    subroutine cc1_associate_not_allocatable()
        ! An associate name is not allocatable, even when its selector is
        integer, allocatable :: x(:)
        allocate(x(3))
        associate (y => x)
            allocate(y(3))
            deallocate(y)
        end associate
    end subroutine
end module

! A CYCLE statement may not leave a DO CONCURRENT construct (F2023 C1139). It
! may cycle the DO CONCURRENT construct itself or a loop nested in it.
module cc1_cycle_do_concurrent_m
contains
    subroutine cc1_cycle_do_concurrent()
        integer :: i, j, a(4)
        a = 0
        outer: do j = 1, 2
            do concurrent (i = 1:4)
                if (i == 2) cycle outer  ! {Error} `cycle` statements cannot leave a `do concurrent` loop
                do while (a(i) > 0)
                    cycle outer  ! {Error} `cycle` statements cannot leave a `do concurrent` loop
                end do
                a(i) = i
            end do
        end do outer
        dc: do concurrent (i = 1:4)
            do concurrent (j = 1:2)
                if (j == i) cycle dc  ! {Error} `cycle` statements cannot leave a `do concurrent` loop
            end do
            inner: do j = 1, 2
                if (j == i) cycle dc
                if (j == 2) cycle inner
            end do inner
            block
                if (i == 3) cycle
            end block
        end do dc
    end subroutine
end module

! A RETURN statement may not appear within a DO CONCURRENT construct (F2023
! C1140), also when nested in another construct inside it.
module cc1_return_do_concurrent_m
contains
    subroutine cc1_return_do_concurrent(a)
        integer, intent(inout) :: a(:)
        integer :: i, j
        do concurrent (i = 1:size(a))
            if (i == 2) return  ! {Error} `return` statement is not allowed in a `do concurrent` loop
            do j = 1, 2
                block
                    if (j == i) return  ! {Error} `return` statement is not allowed in a `do concurrent` loop
                end block
            end do
            do concurrent (j = 1:2)
                if (j == i) return  ! {Error} `return` statement is not allowed in a `do concurrent` loop
            end do
            a(i) = i
        end do
        do i = 1, size(a)
            if (a(i) == 0) return
        end do
        return
    end subroutine
    subroutine cc1_alternate_return_do_concurrent(n, *)
        integer, intent(in) :: n
        integer :: i
        do concurrent (i = 1:n)
            if (i == 2) return 1  ! {Error} `return` statement is not allowed in a `do concurrent` loop
        end do
    end subroutine
end module

module cc1_vector_subscript_component_bounds_m
contains
    subroutine cc1_vector_subscript_component_bounds()
        ! A constant index of a component selected through a vector subscript
        ! is checked against the bounds of the component
        type :: cc1_vscb_u
            integer :: v(3)
        end type
        type :: cc1_vscb_t
            type(cc1_vscb_u) :: b(2)
            type(cc1_vscb_u) :: c(-1:1)
        end type
        type(cc1_vscb_t) :: a(3)
        integer :: r(3)
        r = a([1, 2, 3])%b(3)%v(1)  ! {Error} Array index 3 is out of bounds (1 to 2) in dimension 1
        r = a([1, 2, 3])%c(2)%v(1)  ! {Error} Array index 2 is out of bounds (-1 to 1) in dimension 1
    end subroutine
end module

module cc1_pointer_assign_constant_c_m
    integer, parameter :: cc1_pac_mc = 3
end module

! A named constant, or a subobject of one, is not a variable, so it cannot be
! a pointer assignment target (F2023 C1028). Neither is an associate name of a
! named constant. A named constant in a subscript of a target is fine.
module cc1_pointer_assign_constant_m
contains
    subroutine cc1_pointer_assign_constant()
        use cc1_pointer_assign_constant_c_m, only: cc1_pac_renamed => cc1_pac_mc
        type :: cc1_pac_t
            integer :: a
        end type
        integer, parameter :: c = 5, k = 2
        integer, parameter :: idx(4) = [1, 2, 3, 4]
        type(cc1_pac_t), parameter :: tp = cc1_pac_t(7)
        integer, target :: x(4)
        integer, pointer :: p, dd(:)
        dd => idx  ! {Error} pointer assignment target `idx` is a named constant, not a variable
        dd => idx(2:4)  ! {Error} pointer assignment target `idx` is a named constant, not a variable
        p => c  ! {Error} pointer assignment target `c` is a named constant, not a variable
        p => tp%a  ! {Error} pointer assignment target `tp` is a named constant, not a variable
        p => cc1_pac_renamed  ! {Error} pointer assignment target `cc1_pac_renamed` is a named constant, not a variable
        associate (a => idx)
            dd => a  ! {Error} pointer assignment target `a` is associated with a constant, not a variable
        end associate
        p => x(k)
    end subroutine
end module

! A constant subscript outside the bounds is a warning in an executable
! statement, which may never be executed, but an error where the value is
! needed at compile time (#20614).
subroutine cc1_out_of_bounds_constant_subscripts()
    implicit none
    integer, parameter :: a(2) = [1, 2]
    integer :: i, x(4)
    data x(5) /1/  ! {Error} Array index 5 is out of bounds (1 to 4) in dimension 1
    i = 1
    select case (i)
    case (a(3))  ! {Error} Array index 3 is out of bounds (1 to 2) in dimension 1
        i = 2
    end select
    select case (i)
    case (a(0):5)  ! {Error} Array index 0 is out of bounds (1 to 2) in dimension 1
        i = 3
    end select
    block
        integer, parameter :: kb = a(5)  ! {Error} Array index 5 is out of bounds (1 to 2) in dimension 1
    end block
end subroutine

module cc1_slash_init_repeat_m
    integer, parameter :: cc1_rep = 2
    ! The warning's location is the whole declarator, not just the count
    integer cc1_rep_arr(cc1_rep) /cc1_rep*6/
    enum, bind(c)
        enumerator :: cc1_rep_red /cc1_rep*5/  ! {Error} Enumerator must be initialized with an integer expression
    end enum
end module

module cc1_slash_init_hint_m
    ! The hint is the declaration in modern syntax, with its own type spec
    integer, parameter :: cc1_hint_n = 3
    real cc1_hint_x /1.0/
    integer cc1_hint_lst(3) /1, 2, 3/
    integer cc1_hint_lit(5) /2*1, 3*2/
    integer cc1_hint_mix(5) /2*1, cc1_hint_n*2/
    character(len=3) cc1_hint_c /'abc'/
    character(len=2) cc1_hint_cr(4) /cc1_hint_n*'ab', 'xy'/
    integer(8) cc1_hint_i8 /12345678901_8/, cc1_hint_i8a(3) /3*7/
    integer cc1_hint_i /1/, cc1_hint_j(2) /2*0/
    ! No hint: a `spread` of `integer(4)` values would not convert them
    integer(8) cc1_hint_i8m(5) /2*1, cc1_hint_n*2/
end module

module cc1_slash_init_hint_t_m
    type :: cc1_hint_pt
        integer :: v
    end type
    type :: cc1_hint_tk(k)
        integer, kind :: k = 4
        integer(k) :: v
    end type
end module

module cc1_slash_init_hint_2_m
    use cc1_slash_init_hint_t_m, only: cc1_hint_q => cc1_hint_pt, cc1_hint_tk
    ! The type is named as in this scope; no hint for a parameterized one
    type(cc1_hint_q) cc1_hint_xr /cc1_hint_q(7)/, cc1_hint_xa(2) /2*cc1_hint_q(3)/
    type(cc1_hint_tk(8)) cc1_hint_pdt /cc1_hint_tk(8)(5)/
    ! The diagnostics of a value are reported once, by the initializer
    real cc1_hint_ovf(2) /1e999, 1.0/
    integer(8) cc1_hint_big(3) /99999999999999999999_8, 1_8, 2_8/  ! {Error} integer constant '99999999999999999999' is out of range for integer(8)
end module

module cc1_coindexed_array_m
    type :: cc1_coindexed_array_t
        integer, allocatable :: c(:)[:]
    end type
contains
    subroutine cc1_coindexed_array(t)
        type(cc1_coindexed_array_t), intent(inout) :: t
        ! A coindexed array needs a section subscript list
        integer, save :: a(3)[*], m2(2,2)[*]
        integer :: b(3), b2(2,2)
        b = a[1]
        b = t%c[1]
        b = a(:)[1]
        b = t%c(:)[1]
        b2 = m2[1]
        b2 = m2(:,:)[1]
    end subroutine
end module

module cc1_dim_attr_m
    integer, dimension :: bare_dim
    integer, dimension :: bare_dim_arr(5)
    integer, dimension(2), dimension(3) :: dup_dim
    integer, dimension(..) :: local_ar
contains
    subroutine cc1_dim_attr_sub(x)
        integer, dimension(5, ..), intent(in) :: x
    end subroutine
end module

module cc1_eoshift_boundary_rank_m
contains
    subroutine cc1_eoshift_boundary_rank()
        integer :: a1(3), r1(3), b1(1)
        integer :: a2(2, 2), r2(2, 2), b2(2, 2)
        r1 = eoshift(a1, 1, boundary=b1)
        r2 = eoshift(a2, 1, boundary=b2)
    end subroutine
end module

module cc1_data_struct_ctor_nonconst_m
    implicit none
    type :: cc1_dsc_t
        integer :: a
    end type
    type :: cc1_dsc_alloc_t
        integer, allocatable :: a
    end type
contains
    subroutine cc1_data_struct_ctor_nonconst()
        integer :: n, i
        type(cc1_dsc_t) :: x, arr1(2), arr2(2), arr3(2)
        type(cc1_dsc_alloc_t) :: xa
        data x / cc1_dsc_t(n) /
        data arr1(1) / cc1_dsc_t(n) /
        data arr2 / cc1_dsc_t(1), cc1_dsc_t(n) /
        data (arr3(i), i=1,2) / cc1_dsc_t(1), cc1_dsc_t(n) /
        data xa / cc1_dsc_alloc_t(1) /
    end subroutine
end module

! A pointer, intent(in) dummy cannot appear in a pointer association context
! (=>, allocate, deallocate, nullify, or as actual to a pointer intent(out/inout)
! dummy), and neither can a pointer or allocatable component of a non-pointer
! intent(in) dummy. Assigning to the pointer's target or modifying a component
! reached through an earlier pointer is valid.
module cc1_pointer_intent_in_assoc_ctx
    implicit none
    type :: cc1_pin_box
        integer, pointer :: q => null()
        integer, allocatable :: a
    end type
contains
    subroutine cc1_pin_ptr_inout(x)
        integer, pointer, intent(inout) :: x
        nullify(x)
    end subroutine

    subroutine cc1_pin_ptr_out(x)
        integer, pointer, intent(out) :: x
        nullify(x)
    end subroutine

    subroutine cc1_pin_checks(p, pa, b, bp, a_in)
        integer, pointer, intent(in) :: p
        integer, pointer, intent(in) :: pa(:)
        type(cc1_pin_box), intent(in) :: b
        type(cc1_pin_box), pointer, intent(in) :: bp
        integer, allocatable, intent(in) :: a_in
        integer, target :: y, arr(3)

        ! Valid: defining the target or modifying through an earlier pointer.
        p = 1
        pa = 2
        b%q = 3
        bp%q => y
        allocate(bp%a)
        deallocate(bp%a)
        nullify(bp%q)
        call cc1_pin_ptr_inout(bp%q)

        ! Invalid: pointer association / allocation contexts on intent(in).
        p => y  ! {Error} cannot pointer-assign to intent(in) variable `p`
        p => null()  ! {Error} cannot pointer-assign to intent(in) variable `p`
        pa(1:3) => arr  ! {Error} cannot pointer-assign to intent(in) variable `pa`
        allocate(p)  ! {Error} cannot allocate intent(in) variable `p`
        deallocate(p)  ! {Error} cannot deallocate intent(in) variable `p`
        nullify(p)  ! {Error} cannot nullify intent(in) variable `p`
        call cc1_pin_ptr_inout(p)  ! {Error} Argument `p` with intent(in) passed to a dummy argument with modifying intent
        call cc1_pin_ptr_out(p)  ! {Error} Argument `p` with intent(in) passed to a dummy argument with modifying intent
        b%q => y  ! {Error} cannot pointer-assign to intent(in) variable `b`
        allocate(b%q)  ! {Error} cannot allocate intent(in) variable `b`
        deallocate(b%q)  ! {Error} cannot deallocate intent(in) variable `b`
        nullify(b%q)  ! {Error} cannot nullify intent(in) variable `b`
        call cc1_pin_ptr_inout(b%q)  ! {Error} Argument `b` with intent(in) passed to a dummy argument with modifying intent
        allocate(b%a)  ! {Error} cannot allocate intent(in) variable `b`
        deallocate(b%a)  ! {Error} cannot deallocate intent(in) variable `b`
        allocate(a_in)  ! {Error} cannot allocate intent(in) variable `a_in`
        deallocate(a_in)  ! {Error} cannot deallocate intent(in) variable `a_in`
    end subroutine
end module

! F2018 16.9.16, 11.1.3.3, 11.1.11.2: the TARGET= argument of `associated`
! must have the POINTER or TARGET attribute. An associate name in ASSOCIATE
! or SELECT TYPE has TARGET only when its selector is a variable (or data
! pointer function reference) with TARGET or POINTER; parenthesized selectors,
! non-target variables, and non-pointer function results do not confer TARGET.
module cc1_associated_target_attr
    implicit none
    type :: cc1_ata_box
        integer :: x = 1
    end type
contains
    function cc1_ata_make_box() result(res)
        class(*), allocatable :: res
        allocate(res, source=cc1_ata_box(2))
    end function

    subroutine cc1_ata_check()
        integer, target :: t
        integer :: nt
        integer, pointer :: ip
        type(cc1_ata_box), target :: b
        type(cc1_ata_box), pointer :: bp
        class(*), allocatable :: ua
        class(*), pointer :: up
        logical :: ok

        t = 1
        nt = 2
        ip => t
        bp => b
        up => b
        allocate(ua, source=b)

        ok = associated(ip, nt)  ! {Error} 'target' argument of 'associated' intrinsic must be a pointer or target variable or function
        ok = associated(ip, (t))  ! {Error} 'target' argument of 'associated' intrinsic must be a pointer or target variable or function

        associate (a => nt)
            ok = associated(ip, a)  ! {Error} 'target' argument of 'associated' intrinsic must be a pointer or target variable or function
            associate (a2 => a)
                ok = associated(ip, a2)  ! {Error} 'target' argument of 'associated' intrinsic must be a pointer or target variable or function
            end associate
        end associate

        associate (a => (t))
            ok = associated(ip, a)  ! {Error} 'target' argument of 'associated' intrinsic must be a pointer or target variable or function
        end associate

        select type (pval => ua)
        type is (cc1_ata_box)
            ok = associated(bp, pval)  ! {Error} 'target' argument of 'associated' intrinsic must be a pointer or target variable or function
        type is (integer)
            ok = associated(ip, pval)  ! {Error} 'target' argument of 'associated' intrinsic must be a pointer or target variable or function
        end select

        select type (pval => cc1_ata_make_box())
        type is (cc1_ata_box)
            ok = associated(bp, pval)  ! {Error} 'target' argument of 'associated' intrinsic must be a pointer or target variable or function
        end select

        select type (pval => (up))
        type is (cc1_ata_box)
            ok = associated(bp, pval)  ! {Error} 'target' argument of 'associated' intrinsic must be a pointer or target variable or function
        end select

        select type (ua)
        type is (cc1_ata_box)
            ok = associated(bp, ua)  ! {Error} 'target' argument of 'associated' intrinsic must be a pointer or target variable or function
        type is (integer)
            ok = associated(ip, ua)  ! {Error} 'target' argument of 'associated' intrinsic must be a pointer or target variable or function
        end select
    end subroutine
end module

! Private module-level `assignment(=)` cannot be imported by USE ONLY.
module cc1_priv_assign_default_m
    implicit none
    private
    public :: t
    type :: t
        integer :: n
    end type
    interface assignment(=)
        module procedure copy
    end interface
contains
    subroutine copy(left, right)
        type(t), intent(out) :: left
        type(t), intent(in) :: right
        left%n = -right%n
    end subroutine
end module

module cc1_priv_assign_explicit_m
    implicit none
    private :: assignment(=)
    type :: t
        integer :: n
    end type
    interface assignment(=)
        module procedure copy
    end interface
contains
    subroutine copy(left, right)
        type(t), intent(out) :: left
        type(t), intent(in) :: right
        left%n = -right%n
    end subroutine
end module

subroutine cc1_priv_assign_use_default()
    use cc1_priv_assign_default_m, only: t, assignment(=)  ! {Error} private `assignment(=)` cannot be imported from module `cc1_priv_assign_default_m`
end subroutine

subroutine cc1_priv_assign_use_explicit()
    use cc1_priv_assign_explicit_m, only: t, assignment(=)  ! {Error} private `assignment(=)` cannot be imported from module `cc1_priv_assign_explicit_m`
end subroutine

! Pointer components in structure constructors follow F2018 7.5.10 / 10.2.2.3
! type compatibility rules for derived and polymorphic types.
subroutine cc1_struct_ctor_poly_ptr_mismatch(cb, cc, tb, tc, to, up)
    implicit none
    type :: base_t
        integer :: id = 10
    end type
    type, extends(base_t) :: child_t
        integer :: extra = 20
    end type
    type :: other_t
        integer :: id = 30
    end type
    type :: box_type_base
        type(base_t), pointer :: p => null()
    end type
    type :: box_class_base
        class(base_t), pointer :: p => null()
    end type
    type :: box_class_child
        class(child_t), pointer :: p => null()
    end type
    type :: box_int
        integer, pointer :: p => null()
    end type
    class(base_t), intent(in), target :: cb
    class(child_t), intent(in), target :: cc
    type(base_t), intent(in), target :: tb
    type(child_t), intent(in), target :: tc
    type(other_t), intent(in), target :: to
    class(*), intent(in), target :: up
    type(box_type_base) :: b
    type(box_class_base) :: c
    type(box_class_child) :: cch
    type(box_int) :: bi

    ! Valid: same declared type or extension for polymorphic pointer.
    b = box_type_base(p=cb)
    b = box_type_base(p=tb)
    c = box_class_base(p=cb)
    c = box_class_base(p=cc)
    c = box_class_base(p=tb)
    c = box_class_base(p=tc)

    ! Invalid: mismatched derived or polymorphic types.
    b = box_type_base(p=tc)  ! {Error} type mismatch in structure constructor: value of type child_t cannot be the value of pointer component 'p' of type type(base_t)
    b = box_type_base(p=cc)  ! {Error} type mismatch in structure constructor: value of type child_t cannot be the value of pointer component 'p' of type type(base_t)
    b = box_type_base(p=to)  ! {Error} type mismatch in structure constructor: value of type other_t cannot be the value of pointer component 'p' of type type(base_t)
    b = box_type_base(p=up)  ! {Error} type mismatch in structure constructor: value of type class(*) cannot be the value of pointer component 'p' of type type(base_t)
    c = box_class_base(p=to)  ! {Error} type mismatch in structure constructor: value of type other_t cannot be the value of pointer component 'p' of type class(base_t)
    cch = box_class_child(p=cb)  ! {Error} type mismatch in structure constructor: value of type base_t cannot be the value of pointer component 'p' of type class(child_t)
    cch = box_class_child(p=tb)  ! {Error} type mismatch in structure constructor: value of type base_t cannot be the value of pointer component 'p' of type class(child_t)
    bi = box_int(p=up)  ! {Error} type mismatch in structure constructor: value of type class(*) cannot be the value of pointer component 'p' of type integer(4)
end subroutine

! GNU GETLOG needs a definable scalar default character output, warns as a GNU
! extension, and is impure. A user procedure named getlog shadows it.
subroutine cc1_getlog_errors(cc1_gl_in)
    character(*), intent(in) :: cc1_gl_in
    character(100) :: cc1_gl_c, cc1_gl_arr(2)
    integer :: cc1_gl_i
    call getlog(cc1_gl_i)  ! {Error} getlog requires a scalar default-kind character output variable
    call getlog(cc1_gl_arr)  ! {Error} getlog requires a scalar default-kind character output variable
    call getlog('xxx')  ! {Error} getlog requires a scalar default-kind character output variable
    call getlog(cc1_gl_in)  ! {Error} getlog requires a scalar default-kind character output variable
    call getlog()  ! {Error} Incorrect number of arguments passed to the 'getlog' intrinsic.
    call getlog(cc1_gl_c, cc1_gl_i)  ! {Error} Incorrect number of arguments passed to the 'getlog' intrinsic.
    call getlog(cc1_gl_c)
end subroutine cc1_getlog_errors

pure subroutine cc1_getlog_pure(cc1_gl_c)
    character(*), intent(out) :: cc1_gl_c
    call getlog(cc1_gl_c)  ! {Error} Call to impure intrinsic subroutine is not allowed inside a PURE procedure
end subroutine cc1_getlog_pure

subroutine cc1_getlog_shadow()
    integer :: cc1_gl_n
    call getlog(cc1_gl_n)
contains
    subroutine getlog(cc1_gl_n)
        integer, intent(out) :: cc1_gl_n
        cc1_gl_n = 1
    end subroutine getlog
end subroutine cc1_getlog_shadow

! The size of the shape is not constant if a loop has run-time bounds, also when
! the type-spec converts the loop
subroutine cc1_reshape_shape_size(cc1_rs_v, cc1_rs_s, cc1_rs_n)
    integer, intent(in) :: cc1_rs_v(6), cc1_rs_s(3), cc1_rs_n
    integer(8) :: cc1_rs_k(1)
    integer :: cc1_rs_i
    cc1_rs_k = 1
    print *, reshape(cc1_rs_v, [integer(8) :: (cc1_rs_s(cc1_rs_i), cc1_rs_i=1,cc1_rs_n), cc1_rs_k(1:1)])  ! {Error} `shape` array in reshape intrinsic should be of constant size
end subroutine cc1_reshape_shape_size

! Without a USE statement, only the names of intrinsic procedures are accepted
! in addition to the entities of the module.
module cc1_access_stmt_no_use_m
    implicit none
    private :: aint, sqrt
    private :: cc1_asn_missing  ! {Error} 'cc1_asn_missing' in a private statement is not declared in module 'cc1_access_stmt_no_use_m'
    public :: ieee_value  ! {Error} 'ieee_value' in a public statement is not declared in module 'cc1_access_stmt_no_use_m'
    private :: newunit  ! {Error} 'newunit' in a private statement is not declared in module 'cc1_access_stmt_no_use_m'
end module

! An array operand of a defined operation has the rank of the dummy argument.
module cc1_op_rank_m
    implicit none
    type :: cc1_opr_t
        integer :: i = 0
    end type
    interface operator(+)
        module procedure cc1_opr_vector
    end interface
    interface operator(==)
        module procedure cc1_opr_vector
    end interface
    interface operator(.and.)
        module procedure cc1_opr_vector
    end interface
    interface operator(-)
        module procedure cc1_opr_any
    end interface
contains
    integer function cc1_opr_vector(i, a)
        integer, intent(in) :: i
        type(cc1_opr_t), intent(in) :: a(:)
        cc1_opr_vector = i + sum(a%i)
    end function
    integer function cc1_opr_any(a, b)
        type(cc1_opr_t), intent(in) :: a
        class(*), intent(in) :: b(:)
        cc1_opr_any = a%i + size(b)
    end function
    subroutine cc1_opr_use(s, a, k)
        type(cc1_opr_t), intent(in) :: s, a(:, :)
        integer, intent(in) :: k(:, :)
        integer :: n
        n = 4 + a  ! {Error} Operator `+` undefined for the types in the expression `integer(4) + cc1_opr_t[:, :]`
        n = 4 == a  ! {Error} Operands of comparison operator '==' are not comparable: integer == cc1_opr_t[:, :]
        n = 4 .and. a  ! {Error} Left operand must be LOGICAL or LOGICAL array
        n = s - k  ! {Error} Operator `-` undefined for the types in the expression `cc1_opr_t - integer(4)[:, :]`
        n = s - 5  ! {Error} Operator `-` undefined for the types in the expression `cc1_opr_t - integer(4)`
    end subroutine
end module

! An elemental `operator(//)` with an array operand has an array result.
module cc1_elemental_concat_m
    implicit none
    type :: cc1_str
        integer :: n
    end type
    interface operator(//)
        module procedure cat
    end interface
contains
    elemental type(cc1_str) function cat(a, b)
        type(cc1_str), intent(in) :: a, b
        cat%n = 10*a%n + b%n
    end function
end module

subroutine cc1_elemental_concat()
    use cc1_elemental_concat_m
    implicit none
    type(cc1_str) :: a(2), s
    s = a // s  ! {Error} an array cannot be assigned to a scalar
    s = s // a  ! {Error} an array cannot be assigned to a scalar
end subroutine

! RECL= is for direct and sequential access only.
subroutine cc1_open_recl()
    integer :: cc1_or_u
    open(newunit=cc1_or_u, file='cc1.dat', access='stream', recl=80)  ! {Error} `recl` is not permitted with access='stream'
    open(newunit=cc1_or_u, file='cc1.dat', access='sequential', recl=80)
end subroutine cc1_open_recl

module cc1_image_control_specifiers_m
    use iso_fortran_env, only: team_type
contains
    subroutine cc1_sync_all_stat_twice()
        integer :: s, t
        sync all (stat=s, stat=t)  ! {Error} `stat` specifier of `sync all` must not appear more than once
    end subroutine
    subroutine cc1_sync_memory_errmsg_twice()
        character(len=20) :: m1, m2
        sync memory (errmsg=m1, errmsg=m2)  ! {Error} `errmsg` specifier of `sync memory` must not appear more than once
    end subroutine
    subroutine cc1_sync_images_stat_twice()
        integer :: s, t
        character(len=20) :: m1
        sync images (*, stat=s, errmsg=m1, stat=t)  ! {Error} `stat` specifier of `sync images` must not appear more than once
    end subroutine
    subroutine cc1_form_team_new_index_twice()
        type(team_type) :: tm
        form team (1, tm, new_index=1, new_index=2)  ! {Error} `new_index` specifier of `form team` must not appear more than once
    end subroutine
    subroutine cc1_sync_all_new_index()
        sync all (new_index=1)  ! {Error} `new_index` is not a valid specifier of `sync all`
    end subroutine
end module

! The array-spec of an entity in a POINTER or TARGET statement
subroutine cc1_attr_stmt_shape(cc1_ats_r, cc1_ats_d)
    implicit none
    integer :: cc1_ats_p, cc1_ats_t(3), cc1_ats_r, cc1_ats_d(2), cc1_ats_l
    pointer :: cc1_ats_p(4)  ! {Error} Pointer array 'cc1_ats_p' must have a deferred shape
    target :: cc1_ats_t(3)  ! {Error} Duplicate DIMENSION attribute specified
    pointer :: cc1_ats_r(..)  ! {Error} Pointer array 'cc1_ats_r' must have a deferred shape
    target :: cc1_ats_d(..)  ! {Error} Duplicate DIMENSION attribute specified
    target :: cc1_ats_l(..)  ! {Error} Assumed-rank variable 'cc1_ats_l' must be a dummy argument.
end subroutine cc1_attr_stmt_shape

subroutine cc1_assigned_format_not_format()
    implicit none
    integer :: f, g
    assign 10 to f
10  continue
    print g  ! {Error} no ASSIGN statement assigns the label of a FORMAT statement to `g`
    write(*, f) 1  ! {Error} no ASSIGN statement assigns the label of a FORMAT statement to `f`
end subroutine

! The name of a generic interface is the name of a procedure only if exactly
! one specific procedure of the interface has that name.
module cc1_generic_proc_name_a
    interface cc1_gpn
        module procedure cc1_gpn
    end interface
    interface cc1_gpn_other
        module procedure cc1_gpn_specific
    end interface
    interface cc1_gpn_third  ! its specific procedure is the name of another generic interface
        module procedure cc1_gpn
    end interface
contains
    integer function cc1_gpn(x)
        integer, intent(in) :: x
        cc1_gpn = x
    end function cc1_gpn
    integer function cc1_gpn_specific(x)
        integer, intent(in) :: x
        cc1_gpn_specific = x
    end function cc1_gpn_specific
    subroutine cc1_gpn_apply(cc1_gpn_f)
        interface
            integer function cc1_gpn_f(x)
                integer, intent(in) :: x
            end function cc1_gpn_f
        end interface
        print *, cc1_gpn_f(1)
    end subroutine cc1_gpn_apply
end module cc1_generic_proc_name_a

module cc1_generic_proc_name_b
    interface cc1_gpn
        module procedure cc1_gpn
    end interface
contains
    integer function cc1_gpn(x)
        real, intent(in) :: x
        cc1_gpn = int(x)
    end function cc1_gpn
end module cc1_generic_proc_name_b

subroutine cc1_generic_proc_name_errors()
    use cc1_generic_proc_name_a
    use cc1_generic_proc_name_b
    call cc1_gpn_apply(cc1_gpn)  ! {Error} the name 'cc1_gpn' is ambiguous: more than one specific procedure of the generic interface 'cc1_gpn' has this name
    call cc1_gpn_apply(cc1_gpn_other)  ! {Error} Symbol 'cc1_gpn_other' must be a variable or a procedure
    call cc1_gpn_apply(cc1_gpn_third)  ! {Error} Symbol 'cc1_gpn_third' must be a variable or a procedure
    print *, cc1_gpn(1), cc1_gpn(1.0)
end subroutine cc1_generic_proc_name_errors

subroutine cc1_equivalence_inconsistent_sets()
    integer :: a(10), b(3)
    equivalence (a, b), (a(4), b)  ! {Error} inconsistent EQUIVALENCE: 'b' is already associated at another position
end subroutine

subroutine cc1_equivalence_inconsistent_chain()
    integer :: a(4), b(4), c(2)
    equivalence (a, b), (b(2), c)
    equivalence (c, a(3))  ! {Error} inconsistent EQUIVALENCE: 'a' is already associated at another position
end subroutine

subroutine cc1_equivalence_same_array()
    integer :: a(4)
    equivalence (a(1), a(2))  ! {Error} inconsistent EQUIVALENCE: 'a' is already associated at another position
end subroutine

subroutine cc1_equivalence_subscript()
    integer :: a(4), b(2)
    equivalence (a(5), b)  ! {Error} Array index 5 is out of bounds (1 to 4) in dimension 1
end subroutine

subroutine cc1_equivalence_named_constant()
    integer, parameter :: a(4) = 1
    integer :: b(2)
    equivalence (a, b)  ! {Error} named constant 'a' cannot be an equivalence object
end subroutine

! DTIME (GNU extension) takes a real(4) array of size 2 or more.
subroutine dtime_invalid_args(t, d, short, n, c)
    implicit none
    real(4), intent(out) :: t(2)
    real(8), intent(out) :: d(2)
    real(4), intent(out) :: short(1)
    integer, intent(out) :: n
    real(4), intent(in) :: c(2)
    real(4) :: r
    r = dtime(d)  ! {Error} dtime requires one rank-1 real(4) output array of size at least 2
    r = dtime(short)  ! {Error} dtime requires one rank-1 real(4) output array of size at least 2
    r = dtime(c)  ! {Error} dtime requires one rank-1 real(4) output array of size at least 2
    call dtime(d, r)  ! {Error} dtime values argument must be a rank-1 real(4) output array of size at least 2
    call dtime(t, n)  ! {Error} dtime time argument must be a scalar real(4) output variable
    call dtime(t)  ! {Error} Incorrect number of arguments passed to the 'dtime' intrinsic
end subroutine

! Not supported yet: the entry point `cc1_entry_class_set` has a polymorphic dummy argument,
! `cc1_entry_final_set` and `cc1_entry_final_component_set` a finalizable one, that the
! procedure itself does not have.
subroutine cc1_entry_class(n)  ! {Error} Argument type not supported yet
    type :: t
        integer :: i
    end type
    integer :: n
    class(t) :: v
    n = 1
    return
    entry cc1_entry_class_set(v)
    v%i = 2
end subroutine

module cc1_entry_final_m
    type :: t
        integer :: i
    contains
        final :: finish
    end type
contains
    subroutine finish(x)
        type(t), intent(inout) :: x
    end subroutine

    subroutine cc1_entry_final(n)  ! {Error} Argument type not supported yet
        integer :: n
        type(t) :: v
        n = 1
        return
        entry cc1_entry_final_set(v)
        v%i = 2
    end subroutine
end module

module cc1_entry_final_component_m
    use cc1_entry_final_m, only: t
    type :: holder
        type(t) :: a
    end type
contains
    subroutine cc1_entry_final_component(n)  ! {Error} Argument type not supported yet
        integer :: n
        type(holder) :: v
        n = 1
        return
        entry cc1_entry_final_component_set(v)
        v%a%i = 2
    end subroutine
end module

! The bounds of `w` depend on allocatable `p`, which the procedure itself does not have.
subroutine cc1_entry_bounds(k)  ! {Error} Argument type not supported yet
    type :: t
        integer :: n
    end type
    integer :: k
    type(t), allocatable :: p
    integer :: w(p%n)
    k = 1
    return
    entry cc1_entry_bounds_set(p, w)
    w = k
end subroutine

! An associate name for the selector of SELECT TYPE, or for a part of it, in a
! type guard block is only definable when the selector is
subroutine cc1_select_type_guard_associate(w)
    type :: base_t
        integer :: i = 0
    end type
    type, extends(base_t) :: child_t
        real :: a(3) = 0
    end type
    class(base_t), intent(in) :: w
    select type (w)
    class is (child_t)
        associate (a => w%a, q => w)
            a = 1  ! {Error} an associate name with a nondefinable selector cannot appear in a variable definition context
            q%i = 2  ! {Error} an associate name with a nondefinable selector cannot appear in a variable definition context
        end associate
    type is (child_t)
        associate (a => w%a, q => w)
            read *, a  ! {Error} an associate name with a nondefinable selector cannot appear in a variable definition context
            q%a = 3  ! {Error} an associate name with a nondefinable selector cannot appear in a variable definition context
        end associate
    end select
end subroutine

! An operand of a user-defined operator has the rank of the dummy argument.
module cc1_defop_rank_m
    implicit none
    type :: cc1_left_t
        integer :: i = 0
    contains
        procedure :: cc1_left_int
        generic :: operator(.bound.) => cc1_left_int
    end type
    type :: cc1_right_t
        integer :: i = 0
    contains
        procedure, pass(y) :: cc1_right_left
        generic :: operator(.bound.) => cc1_right_left
    end type
    interface operator(.scalararg.)
        module procedure cc1_scalar, cc1_scalar_scalar
    end interface
    interface operator(.anyarg.)
        module procedure cc1_any, cc1_any_any
    end interface
contains
    integer function cc1_left_int(x, y)
        class(cc1_left_t), intent(in) :: x
        integer, intent(in) :: y
        cc1_left_int = x%i + y
    end function
    integer function cc1_right_left(x, y)
        class(cc1_left_t), intent(in) :: x
        class(cc1_right_t), intent(in) :: y
        cc1_right_left = x%i + y%i
    end function
    integer function cc1_scalar(x)
        real, intent(in) :: x
        cc1_scalar = int(x)
    end function
    integer function cc1_scalar_scalar(x, y)
        real, intent(in) :: x, y
        cc1_scalar_scalar = int(x + y)
    end function
    integer function cc1_any(x)
        class(*), intent(in) :: x
        cc1_any = 1
    end function
    integer function cc1_any_any(x, y)
        class(*), intent(in) :: x, y(:)
        cc1_any_any = size(y)
    end function
    subroutine cc1_defop_rank_use(a, p, g, l, r)
        real, allocatable, intent(in) :: a(:)
        real, pointer, intent(in) :: p(:, :)
        real, intent(in) :: g(..)
        type(cc1_left_t), intent(in) :: l(:)
        type(cc1_right_t), intent(in) :: r
        integer :: n
        n = .scalararg. a(1)
        n = .anyarg. a(1)
        n = a(1) .anyarg. a
        n = l(1) .bound. r
        n = .scalararg. a  ! {Error} no matching procedure: rank 1 operand, scalar dummy
        n = .scalararg. p  ! {Error} no matching procedure: rank 2 operand, scalar dummy
        n = .scalararg. g  ! {Error} no matching procedure: assumed-rank operand, scalar dummy
        n = a(1) .scalararg. g  ! {Error} no matching procedure: assumed-rank operand, scalar dummy
        n = .anyarg. a  ! {Error} no matching procedure: rank 1 operand, scalar class(*) dummy
        n = .anyarg. g  ! {Error} no matching procedure: assumed-rank operand, scalar class(*) dummy
        n = a(1) .anyarg. p  ! {Error} no matching procedure: rank 2 operand, rank 1 class(*) dummy
        n = a(1) .anyarg. g  ! {Error} no matching procedure: assumed-rank operand, rank 1 class(*) dummy
        n = l .bound. r  ! {Error} no matching procedure: rank 1 operand, scalar dummy
    end subroutine
end module

subroutine assign_real_variable_in_continue_compilation_1()
    implicit none
    real :: x
    go to 10
5   go to x, (20)  ! {Error} the variable `x` of an assign or assigned go to statement must be a scalar integer(4)
10  assign 20 to x  ! {Error} the variable `x` of an assign or assigned go to statement must be a scalar integer(4)
    go to 5
20  continue
end subroutine

subroutine assign_kind_and_rank_in_continue_compilation_1(y)
    implicit none
    class(*) :: y
    integer :: n(3)
    integer(8) :: n8
    integer(2) :: n2
    assign 10 to n8  ! {Error} the variable `n8` of an assign or assigned go to statement must be a scalar integer(4)
    assign 10 to n2  ! {Error} the variable `n2` of an assign or assigned go to statement must be a scalar integer(4)
    assign 10 to n  ! {Error} the variable `n` of an assign or assigned go to statement must be a scalar integer(4)
    assign 10 to y  ! {Error} the variable `y` of an assign or assigned go to statement must be a scalar integer(4)
10  continue
end subroutine

subroutine goto_into_rank_default_in_continue_compilation_1(a)
    integer, intent(in) :: a(..)
    go to 10  ! {Error} branch to label 10 enters a BLOCK construct from outside it
    select rank (a)
    rank (1)
        print *, "one"
    rank default
10      print *, "default"
    end select
end subroutine

subroutine goto_into_type_is_in_continue_compilation_1(x)
    class(*), intent(in) :: x
    go to 10  ! {Error} branch to label 10 enters a BLOCK construct from outside it
    select type (x)
    type is (integer)
10      print *, "integer"
    end select
end subroutine

subroutine cc1_bessel_orders()
    integer :: cc1_bo_n(2)
    real :: cc1_bo_x, cc1_bo_v(2), cc1_bo_r(2)
    cc1_bo_r = bessel_jn(1.0, 2, cc1_bo_x)  ! {Error} argument 1 of `bessel_jn` with three arguments must be an integer scalar
    cc1_bo_r = bessel_jn(1, cc1_bo_n, cc1_bo_x)  ! {Error} argument 2 of `bessel_jn` with three arguments must be an integer scalar
    cc1_bo_r = bessel_yn(1, 2, 3)  ! {Error} argument 3 of `bessel_yn` with three arguments must be a real scalar
    cc1_bo_r = bessel_yn(1, 2, cc1_bo_v)  ! {Error} argument 3 of `bessel_yn` with three arguments must be a real scalar
    cc1_bo_r = bessel_jn(-1, 0, cc1_bo_x)  ! {Error} argument 1 of `bessel_jn` with three arguments must not be negative
    cc1_bo_r = bessel_jn(2147483648_8, 2147483649_8, cc1_bo_x)  ! {Error} argument 1 of `bessel_jn` with three arguments must not be greater than 2147483647
    cc1_bo_r = bessel_yn(1, 4294967298_8, cc1_bo_x)  ! {Error} argument 2 of `bessel_yn` with three arguments must not be greater than 2147483647
end subroutine cc1_bessel_orders

subroutine cc1_data_implied_do_control()
    integer :: cc1_dl_a(3), cc1_dl_b(3), cc1_dl_c(3), cc1_dl_d(3), i, j
    integer, save :: n = 1
    data (cc1_dl_a(i), i=1,3,0) /1, 2, 3/  ! {Error} the step of a data implied do loop must not be zero
    data ((cc1_dl_b(i*(i-1)/2+j), j=1,i), i=1,2) /1, 2/  ! {Error} DATA statement element count mismatch: 3 elements on left-hand side, 2 values on right-hand side
    data (cc1_dl_c(i), i=3,1,-1) /1, 2/  ! {Error} DATA statement element count mismatch: 3 elements on left-hand side, 2 values on right-hand side
    data (cc1_dl_d(i+n), i=1,2) /1, 2/  ! {Error} a subscript in a data implied do loop must be a scalar integer constant expression
end subroutine cc1_data_implied_do_control

character(len=5, kind=*) function cc1_star_kind_1()  ! {Error} Expected initialization expression for kind
    cc1_star_kind_1 = "ab"
end function cc1_star_kind_1

character(5, *) function cc1_star_kind_2()  ! {Error} Expected initialization expression for kind
    cc1_star_kind_2 = "ab"
end function cc1_star_kind_2

character(kind=:, len=5) function cc1_colon_kind()  ! {Error} Expected initialization expression for kind
    cc1_colon_kind = "ab"
end function cc1_colon_kind

! A second part of nonzero rank after an element of an array component
module cc1_part_rank_mod
    implicit none
    type :: cc1_leaf_t
        integer :: w = 1, v(2) = 2
    end type
    type :: cc1_twig_t
        type(cc1_leaf_t) :: leaf(2)
        type(cc1_leaf_t), allocatable :: bud(:)
    end type
    type :: cc1_tree_t
        type(cc1_twig_t) :: twig(4)
    end type
contains
    subroutine cc1_part_rank_use(t)
        type(cc1_tree_t), intent(in) :: t
        print *, t%twig(2:3)%leaf(1:2)%w  ! {Error} The expression with derived types contains two or more arrays.
        print *, t%twig(2:3)%leaf(1)%v(1:2)  ! {Error} The expression with derived types contains two or more arrays.
        print *, t%twig(2:3)%bud(1)%w  ! {Error} The expression with derived types contains two or more arrays.
        print *, t%twig(2:3)%leaf(1)%v(2)
    end subroutine
end module

! The specifiers of a WAIT statement
subroutine cc1_wait_specifiers()
    integer :: cc1_wt_i, cc1_wt_j, cc1_wt_a(2)
    real :: cc1_wt_r
    integer, parameter :: cc1_wt_p = 1
    wait(iostat=cc1_wt_i)  ! {Error} `unit` must be present in a wait statement
    wait(10, 20)  ! {Error} only the unit can be given without a keyword in a wait statement
    wait(10, unit=20)  ! {Error} duplicate argument `unit` in a wait statement
    wait(10, iostat=cc1_wt_i, iostat=cc1_wt_j)  ! {Error} duplicate argument `iostat` in a wait statement
    wait(10, status='keep')  ! {Error} invalid argument `status` in a wait statement
    wait(cc1_wt_r)  ! {Error} `unit` in a wait statement must be a scalar integer
    wait(10, id=cc1_wt_a)  ! {Error} `id` in a wait statement must be a scalar integer
    wait(10, iostat=cc1_wt_r)  ! {Error} `iostat` in a wait statement must be a scalar integer
    wait(10, iomsg=cc1_wt_i)  ! {Error} `iomsg` in a wait statement must be a scalar character
    wait(10, iostat=cc1_wt_p)  ! {Error} non-variable expression for `iostat`
    wait(10, err=77)  ! {Error} err= label 77 is not defined
    wait(10, id=cc1_wt_i, iostat=cc1_wt_j)
end subroutine cc1_wait_specifiers

! A WAIT statement in a pure procedure, and IOSTAT= with an INTENT(IN) dummy
pure subroutine cc1_wait_pure(cc1_wtp_u)
    integer, intent(in) :: cc1_wtp_u
    wait(cc1_wtp_u)  ! {Error} WAIT statement is not allowed inside a PURE procedure
end subroutine cc1_wait_pure

subroutine cc1_wait_intent_in(cc1_wti_i)
    integer, intent(in) :: cc1_wti_i
    wait(10, iostat=cc1_wti_i)  ! {Error} Cannot assign to an intent(in) variable `cc1_wti_i`
end subroutine cc1_wait_intent_in

! An assignment in the executable part is not a statement function definition
subroutine cc1_late_statement_function(n)
    implicit none
    integer, intent(inout) :: n
    integer :: k(3)
    real :: w
    k(n) = 2
    w(n) = 3.0  ! {Error} 'w' is not an array; a statement function definition must precede the executable statements
    if (n > 1) then
        w(n) = 4.0  ! {Error} 'w' is not an array; a statement function definition must precede the executable statements
    end if
end subroutine

subroutine cc1_late_statement_function_entry(n)
    implicit none
    integer, intent(inout) :: n
    real :: w
    entry cc1_late_entry(n)
    n = n + 1
    w(n) = 3.0  ! {Error} 'w' is not an array; a statement function definition must precede the executable statements
end subroutine

subroutine cc1_equivalence_structure_elements()
    type :: t
        sequence
        integer :: i, j
    end type
    type(t) :: x(3), y(3)
    equivalence (x(1), y(2))  ! {Error} EQUIVALENCE of an element of the structure array 'y' is not supported yet
end subroutine

subroutine cc1_equivalence_automatic_array(n)
    integer, intent(in) :: n
    integer :: a(n), b
    equivalence (a(1), b)  ! {Error} automatic array 'a' cannot be an equivalence object
    b = 1
end subroutine

subroutine cc1_integer8_out_of_range()
    integer(8) :: k
    k = 9223372036854775808_8  ! {Error} integer constant '9223372036854775808' is out of range for integer(8)
    k = -9223372036854775809_8  ! {Error} integer constant '9223372036854775809' is out of range for integer(8)
    k = 5 - 9223372036854775808_8  ! {Error} integer constant '9223372036854775808' is out of range for integer(8)
    k = -9223372036854775808_8
    print *, k
end subroutine cc1_integer8_out_of_range

! Storage of another type is passed only with --implicit-arg-casting
subroutine cc1_storage_mismatch_int(k)
    integer :: k(2)
    k = 0
end subroutine cc1_storage_mismatch_int

subroutine cc1_storage_mismatch_user()
    type :: cc1_smm_t
        sequence
        integer :: n(2)
    end type
    type(cc1_smm_t) :: x
    call cc1_storage_mismatch_int(x)  ! {Error} Type mismatch in argument `k`: expected `integer(4)[:]` but got `cc1_smm_t`
end subroutine cc1_storage_mismatch_user

! A dummy argument that is an array bound before its declaration cannot be in a
! common block either.
subroutine cc1_forward_bound_common(a, n)
    implicit none
    real :: a(n)
    integer :: n
    common /cc1_dims/ n
    a = 0
end subroutine

subroutine cc1_forward_bound_common_entry(k)
    implicit none
    integer :: k
    real :: a(n)
    integer :: n
    common /cc1_dims_entry/ n
    k = 1
    return
    entry cc1_forward_bound_common_set(a, n)
    a = 0
end subroutine

! A BLOCK DATA unit that is declared EXTERNAL is not a variable
subroutine cc1_external_block_data()
    external :: cc1_block_data
    cc1_block_data = 1  ! {Error} Symbol 'cc1_block_data' must be a variable or a procedure
end subroutine

block data cc1_block_data
    real :: cc1_block_x
    common /cc1_block_common/ cc1_block_x
    data cc1_block_x /1.0/
end block data

! The items of an output implied DO loop with an array item or with a nested
! loop with run-time bounds are stored in a derived type, in which a character
! array component of an item cannot be written.
subroutine cc1_implied_do_character_array_component(x, k, n)
    type :: cc1_cac_t
        integer :: i = 0
        character(2) :: c(2) = 'ab'
    end type
    type(cc1_cac_t), intent(in) :: x(2)
    integer, intent(in) :: k(2), n
    integer :: i
    print *, (k, x(i), i=1,n)  ! {Error} run-time bounds or step is not supported yet
    print *, (i, x, i=1,n)  ! {Error} run-time bounds or step is not supported yet
    print '(*(2i0,2a))', (i, x(i), i=1,n)
end subroutine

! The start, end and increment of an implied DO loop are scalar integers; only
! an input/output list accepts real ones, with a warning
subroutine cc1_implied_do_control()
    integer :: i, a(4), n(1), b(4)
    logical :: l
    real :: r
    data (b(i), i = 1, 4.2) / 4*0 /  ! {Error} The end expression of the implied do loop must be a scalar integer, not real(4)
    print *, (a(i), i = 1, l)  ! {Error} The end expression of the implied do loop must be a scalar integer, not logical(4)
    print *, (a(i), i = n, 4)  ! {Error} The start expression of the implied do loop must be a scalar integer, not integer(4)[:]
    print *, (a(i), i = 1, 4, "a")  ! {Error} The increment expression of the implied do loop must be a scalar integer, not string
    a = [(i, i = 1, r)]  ! {Error} The end expression of the implied do loop must be a scalar integer, not real(4)
end subroutine cc1_implied_do_control

module cc1_implied_do_lengths_m
    implicit none
    integer :: i
    character(3), parameter :: lengths(3) = [(repeat("a", i), i=1, 3)]  ! {Error} Different `character` lengths 1 and 2 in array constructor
end module

subroutine cc1_random_seed_kinds()
    ! The arguments of RANDOM_SEED are of type default integer
    integer(8) :: cc1_rs_n, cc1_rs_v(8)
    integer :: cc1_rs_m, cc1_rs_w(8)
    call random_seed(size=cc1_rs_n)  ! {Error} argument `size` of random_seed must be of type default integer(4), found integer(8)
    call random_seed(put=cc1_rs_v)  ! {Error} argument `put` of random_seed must be of type default integer(4), found integer(8)
    call random_seed(get=cc1_rs_v)  ! {Error} argument `get` of random_seed must be of type default integer(4), found integer(8)
    call random_seed(size=cc1_rs_m)
    call random_seed(put=cc1_rs_w)
end subroutine cc1_random_seed_kinds

subroutine cc1_equivalence_substring_end()
    character(8) :: s, a
    equivalence (s(5:9), a)  ! {Error} Substring end index exceeds the string length
end subroutine

subroutine cc1_equivalence_substring_start()
    character(8) :: s(2), a
    equivalence (s(2)(0:3), a)  ! {Error} the substring (0:3) is outside of the string, which has length 8
end subroutine

subroutine cc1_equivalence_substring_empty()
    character(8) :: s, a
    equivalence (a, s(4:3))  ! {Error} a substring of length zero cannot be an equivalence object
end subroutine

subroutine cc1_equivalence_substring_variable()
    character(8) :: s, a
    integer :: n = 3
    equivalence (s(n:4), a)  ! {Error} the bounds of a substring in EQUIVALENCE must be constant
end subroutine

subroutine cc1_equivalence_substring_same_string()
    character(8) :: s
    equivalence (s(1:3), s(2:4))  ! {Error} inconsistent EQUIVALENCE: 's' is already associated at another position
end subroutine

subroutine cc1_equivalence_substring_common()
    character(8) :: s, a, b
    integer :: n
    common /cc1_eq_sub/ s
    equivalence (s(2:9), a)  ! {Error} Substring end index exceeds the string length
    equivalence (s(:n), b)  ! {Error} the bounds of a substring in EQUIVALENCE must be constant
end subroutine

! Private namelists cannot be imported by USE ONLY (direct or re-exported).
module cc1_priv_nml_direct_m
    implicit none
    integer :: a = 1, b = 2
    private :: nml_before
    namelist /nml_before/ a
    namelist /nml_after/ b
    private :: nml_after
end module

module cc1_priv_nml_default_m
    implicit none
    private
    integer :: a = 1
    namelist /nml_dflt/ a
end module

module cc1_priv_nml_pub_m
    implicit none
    integer :: a = 1, b = 2
    namelist /nml_pub/ a
    namelist /nml_pub2/ b
end module

module cc1_priv_nml_reexport_named
    use cc1_priv_nml_pub_m, only: nml_pub, nml_alias => nml_pub2
    private :: nml_pub, nml_alias
end module

module cc1_priv_nml_reexport_default
    use cc1_priv_nml_pub_m, only: nml_pub
    private
end module

subroutine cc1_priv_nml_use_direct_before()
    use cc1_priv_nml_direct_m, only: nml_before  ! {Error} Private namelist `nml_before` cannot be imported
end subroutine

subroutine cc1_priv_nml_use_direct_after()
    use cc1_priv_nml_direct_m, only: nml_after  ! {Error} Private namelist `nml_after` cannot be imported
end subroutine

subroutine cc1_priv_nml_use_default()
    use cc1_priv_nml_default_m, only: nml_dflt  ! {Error} Private namelist `nml_dflt` cannot be imported
end subroutine

subroutine cc1_priv_nml_use_reexport_named()
    use cc1_priv_nml_reexport_named, only: nml_pub  ! {Error} Private namelist `nml_pub` cannot be imported
end subroutine

subroutine cc1_priv_nml_use_reexport_renamed()
    use cc1_priv_nml_reexport_named, only: nml_alias  ! {Error} Private namelist `nml_alias` cannot be imported
end subroutine

subroutine cc1_priv_nml_use_reexport_default()
    use cc1_priv_nml_reexport_default, only: nml_pub  ! {Error} Private namelist `nml_pub` cannot be imported
end subroutine

subroutine cc1_sizeof_assumed_size(x)
    use iso_c_binding, only: c_int, c_sizeof
    integer(c_int), intent(in) :: x(*)
    print *, sizeof(x)  ! {Error} argument of `sizeof` must not be an assumed-size array
    print *, c_sizeof(x)  ! {Error} argument of `c_sizeof` must not be an assumed-size array
    print *, sizeof(x(1:2)), c_sizeof(x(1))
end subroutine cc1_sizeof_assumed_size

! An allocate-object that is not a variable
subroutine cc1_allocate_object()
    implicit none
    integer :: ierr
    real :: z(3)
    allocate(cc1_af(3), stat=ierr)  ! {Error} an allocate-object must be a declared variable or a structure component
    allocate(size(z))  ! {Error} an allocate-object must be a declared variable or a structure component
contains
    function cc1_af(n) result(r)
        integer, intent(in) :: n
        real, allocatable :: r(:)
        allocate(r(n))
    end function
end subroutine

! A generic interface and a procedure that it does not include are use
! associated with one name: no generic interface that includes both follows.
module cc1_unmerged_generic
    interface cc1_unmerged
        module procedure cc1_unmerged_logical
    end interface
contains
    integer function cc1_unmerged_logical(x)
        logical, intent(in) :: x
        cc1_unmerged_logical = merge(1, 0, x)
    end function cc1_unmerged_logical
end module cc1_unmerged_generic

module cc1_unmerged_procedure
contains
    integer function cc1_unmerged(x)
        integer, intent(in) :: x
        cc1_unmerged = x
    end function cc1_unmerged
end module cc1_unmerged_procedure

subroutine cc1_unmerged_errors()
    use cc1_unmerged_generic, only: cc1_unmerged
    use cc1_unmerged_procedure, only: cc1_unmerged
    print *, cc1_unmerged(1)  ! {Error} no specific procedure of the generic 'cc1_unmerged' matches the arguments
end subroutine cc1_unmerged_errors

! An EXIT statement with a construct name may not leave a DO CONCURRENT
! construct either, whichever construct it names.
subroutine exit_with_construct_name_1(v, k)
    implicit none
    class(*), intent(in) :: v
    integer, intent(in) :: k
    integer :: i, j, n
    st: select type (v)
    type is (integer)
        do concurrent (i = 1:3)
            if (i == 2) exit st  ! {Error} `exit` statements cannot leave a `do concurrent` loop
        end do
    end select st
    bl: block
        do concurrent (i = 1:3)
            if (i == 2) exit bl  ! {Error} `exit` statements cannot leave a `do concurrent` loop
        end do
    end block bl
    co: if (k > 0) then
        do concurrent (i = 1:3)
            if (i == 2) exit co  ! {Error} `exit` statements cannot leave a `do concurrent` loop
        end do
    end if co
    ca: select case (k)
    case (1)
        do concurrent (i = 1:3)
            if (i == 2) exit ca  ! {Error} `exit` statements cannot leave a `do concurrent` loop
        end do
    end select ca
    lo: do n = 1, 3
        do concurrent (i = 1:3)
            if (i == 2) exit lo  ! {Error} `exit` statements cannot leave a `do concurrent` loop
        end do
    end do lo
    dc: do concurrent (i = 1:3)
        if (i == 2) exit dc  ! {Error} `exit` statements cannot leave a `do concurrent` loop
        do concurrent (j = 1:3)
            if (j == 2) exit dc  ! {Error} `exit` statements cannot leave a `do concurrent` loop
        end do
        inner: do n = 1, 3
            if (n == i) exit inner
        end do inner
    end do dc
end subroutine

subroutine cc1_associate_component_of_element(w)
    type :: cc1_acoe_item
        character(6) :: c
    end type cc1_acoe_item
    type :: cc1_acoe_box
        type(cc1_acoe_item) :: a(3)
    end type cc1_acoe_box
    type(cc1_acoe_box) :: w(:)
    associate (q => w%a(2)%c)  ! {Error} a character component of an element of an array component of an array is not supported yet as a selector in ASSOCIATE
        q(1) = "x"
    end associate
end subroutine cc1_associate_component_of_element

character(kind=*) function cc1_prefix_only_kind_star()  ! {Error} Expected initialization expression for kind
    cc1_prefix_only_kind_star = "a"
end function

character(kind=3) function cc1_prefix_kind_3()  ! {Error} kind 3 is not supported for character, only 1 and 4 are
    cc1_prefix_kind_3 = "a"
end function

! An element of the initial value does not fit in the integer kind
subroutine cc1_array_conversion_overflow()
    integer(1), parameter :: k1(2) = [300.5, 1.0]  ! {Error} Overflow in conversion from 'real(4)' to 'integer(1)'
    integer, save :: k4(2) = [(1.0e10, 0.0), (1.0, 2.0)]  ! {Error} Overflow in conversion from 'complex(4)' to 'integer(4)'
    integer(2) :: k2(2) = [32767.5, -32768.5]
    integer(2) :: k3(2)
    parameter (k3 = [1.0, 7.0e4])  ! {Error} Overflow in conversion from 'real(4)' to 'integer(2)'
end subroutine

! The passed-object dummy argument cannot be a dummy procedure.
module cc1_pass_procedure_m
    type :: cc1_pass_t
    contains
        procedure, pass(f) :: go => cc1_pass_go  ! {Error} Passed object dummy argument f type does not match function argument
    end type
contains
    subroutine cc1_pass_go(f, x)
        interface
            subroutine f()
            end subroutine
        end interface
        class(cc1_pass_t), intent(in) :: x
    end subroutine
end module

subroutine cc1_transfer_empty_mold(n, x)
    type :: cc1_empty_t
    end type
    integer, intent(in) :: n
    integer, intent(in) :: x(n)
    type(cc1_empty_t) :: e(3)
    print *, size(transfer(1.0, e))  ! {Error} array mold of `transfer` must not have a storage size of zero when the source has a storage size greater than zero
    print *, size(transfer([1, 2], e, 2))  ! {Error} array mold of `transfer` must not have a storage size of zero when the source has a storage size greater than zero
    print *, size(transfer(e, e)), size(transfer(x, e))
end subroutine cc1_transfer_empty_mold

module pointer_allocatable_polymorphism_m
    implicit none
    type :: papm_s
        integer :: i = 0
    contains
        procedure :: papm_bound
    end type
    type, extends(papm_s) :: papm_t
    end type
contains
    subroutine papm_class_ptr(w)
        class(papm_s), pointer, intent(in) :: w
    end subroutine
    subroutine papm_type_ptr(w)
        type(papm_s), pointer, intent(in) :: w
    end subroutine
    subroutine papm_class_alloc(w)
        class(papm_s), allocatable :: w
    end subroutine
    subroutine papm_type_alloc(w)
        type(papm_s), allocatable :: w
    end subroutine
    subroutine papm_star_ptr(w)
        class(*), pointer :: w
    end subroutine
    integer function papm_class_alloc_f(w)
        class(papm_s), allocatable :: w
        papm_class_alloc_f = 1
    end function
    integer function papm_bound(self, w)
        class(papm_s), intent(in) :: self
        class(papm_s), pointer, intent(in) :: w
        papm_bound = 1
    end function
end module

! F2018 15.5.2.5: when the actual and the dummy are both pointers or both
! allocatable, the actual is polymorphic if and only if the dummy is, and
! both have the same declared type.
subroutine pointer_allocatable_polymorphism()
    use pointer_allocatable_polymorphism_m
    implicit none
    type(papm_s), pointer :: tp
    class(papm_s), pointer :: cp
    type(papm_s), allocatable :: ta
    class(papm_s), allocatable :: ca
    class(papm_t), pointer :: ctp
    type(papm_s), target :: tt
    type(papm_s) :: y
    integer :: k
    call papm_class_ptr(tp)  ! {Error} the actual argument for pointer dummy argument `w` of type `class(papm_s)` must be polymorphic, but it is `type(papm_s)`
    call papm_type_ptr(cp)  ! {Error} the actual argument for pointer dummy argument `w` of type `type(papm_s)` must not be polymorphic, but it is `class(papm_s)`
    call papm_class_alloc(ta)  ! {Error} the actual argument for allocatable dummy argument `w` of type `class(papm_s)` must be polymorphic, but it is `type(papm_s)`
    call papm_type_alloc(ca)  ! {Error} the actual argument for allocatable dummy argument `w` of type `type(papm_s)` must not be polymorphic, but it is `class(papm_s)`
    call papm_class_ptr(ctp)  ! {Error} the actual argument for pointer dummy argument `w` of type `class(papm_s)` must have the same declared type, but it is `class(papm_t)`
    call papm_star_ptr(tp)  ! {Error} the actual argument for pointer dummy argument `w` of type `class(*)` must be polymorphic, but it is `type(papm_s)`
    k = papm_class_alloc_f(ta)  ! {Error} the actual argument for allocatable dummy argument `w` of type `class(papm_s)` must be polymorphic, but it is `type(papm_s)`
    k = y%papm_bound(tp)  ! {Error} the actual argument for pointer dummy argument `w` of type `class(papm_s)` must be polymorphic, but it is `type(papm_s)`
    call papm_class_ptr(tt)
    call papm_class_ptr(cp)
    call papm_type_ptr(tp)
end subroutine

