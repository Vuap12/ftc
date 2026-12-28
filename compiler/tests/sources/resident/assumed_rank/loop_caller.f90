program check_loop
use m
implicit none
real, allocatable :: x(:), y(:)
allocate(x(4), y(4))
x = 1
y = 0
!$fort enter
call triple(x)
call fill(x, y)
!$fort leave
if (any(y /= [9, 27, 81, 243])) error stop 1
print *, int(sum(y))
!$fort close
end program
