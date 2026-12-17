program intrinsics_531
implicit none
integer(4) :: i
character(len=8, kind=1) :: msg
real(4), dimension(3) :: r
integer(4) :: stat
i = 5
stat = 42
call co_broadcast(i, source_image=1, stat=stat)
if (stat /= 0) then
    error stop
end if
if (i /= 5) then
    error stop
end if
stat = 42
msg = "unset"
call co_broadcast(i, source_image=1, stat=stat, errmsg=msg)
if (stat /= 0) then
    error stop
end if
if (msg /= "unset") then
    error stop
end if
if (i /= 5) then
    error stop
end if
stat = 42
call co_sum(i, stat=stat)
if (stat /= 0) then
    error stop
end if
if (i /= 5) then
    error stop
end if
stat = 42
call co_sum(i, result_image=1, stat=stat, errmsg=msg)
if (stat /= 0) then
    error stop
end if
if (msg /= "unset") then
    error stop
end if
if (i /= 5) then
    error stop
end if
stat = 42
call co_min(i, stat=stat, errmsg=msg)
if (stat /= 0) then
    error stop
end if
if (msg /= "unset") then
    error stop
end if
if (i /= 5) then
    error stop
end if
stat = 42
call co_max(i, result_image=1, stat=stat)
if (stat /= 0) then
    error stop
end if
if (i /= 5) then
    error stop
end if
r = [1.00000000e+00, 2.00000000e+00, 3.00000000e+00]
stat = 42
call co_sum(r, stat=stat)
if (stat /= 0) then
    error stop
end if
if (Any(r /= [1.00000000e+00, 2.00000000e+00, 3.00000000e+00])) then
    error stop
end if
stat = 42
call co_max(r, errmsg=msg)
if (stat /= 42) then
    error stop
end if
if (msg /= "unset") then
    error stop
end if
print *, "ok"
end program intrinsics_531
