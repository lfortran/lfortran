! included by runtime_stacktrace_04.f90
integer :: j
j = i + 1
if (j == 7) error stop "stop on line 4 of the include file"
