module m
use iso_fortran_env, only: int64
implicit integer(kind=int64) (i)
interface run
module procedure work, quiet
end interface
contains
subroutine work(x,key)
integer, intent(in) :: x(3)
integer(8), intent(in) :: key(:)
!$fort observe(x)
end subroutine
subroutine quiet(x,key)
integer, intent(in) :: x(3)
integer(4), intent(in) :: key(:)
end subroutine
subroutine choose(y,z)
integer, parameter :: int64=4
integer, intent(in) :: y(3),z(3)
call run(y,[(i,i=1,3)])
call run(z,[1,2,3])
end subroutine
end module
