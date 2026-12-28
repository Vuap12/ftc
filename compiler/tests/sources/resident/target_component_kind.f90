module m
interface run
  module procedure work, quiet
end interface
contains
subroutine work(x,key)
integer, intent(in) :: x(3)
integer(8), intent(in) :: key
!$fort observe(x)
end subroutine
subroutine quiet(x,key)
integer, intent(in) :: x(3)
integer(4), intent(in) :: key
end subroutine
subroutine host()
integer, parameter :: k=8
type :: t
  integer(k) :: field
end type
type(t) :: outer
contains
subroutine choose(y,z)
integer, parameter :: k=4
integer, intent(in) :: y(3), z(3)
integer(k) :: local
type(t) :: obj
call run(y,obj%field)
call run(z,local)
end subroutine
subroutine shadow(a,b)
integer, parameter :: k=4
type :: t
  integer(k) :: field
end type
integer, intent(in) :: a(3), b(3)
type(t) :: inner(1)
call run(a,outer%field)
call run(b,inner(1)%field)
end subroutine
end subroutine
end module
