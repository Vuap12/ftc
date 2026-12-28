program caller
use forwarding
implicit none
real, allocatable :: x(:)
allocate(x(256))
x = 2
!$fort enter
call update(x)
!$fort leave
if (any(x /= 7)) error stop 1
print *, int(sum(x))
!$fort close
end program
