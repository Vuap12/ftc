program main
use m
implicit none
real, allocatable :: x(:), a(:)
allocate(x(256), a(256))
x = -1
a = -1
!$fort enter
call fill(x, a)
!$fort leave
if (any(x /= 3) .or. any(a /= 3)) error stop 1
print *, int(sum(a))
!$fort close
end program
