module m
use api
use iso_c_binding
contains
subroutine idle(x)
type(record),intent(in) :: x(:)
type(c_ptr) :: addr
addr=c_loc(x(1)%value)
end subroutine
subroutine choose()
call apply(idle)
end subroutine
end module
