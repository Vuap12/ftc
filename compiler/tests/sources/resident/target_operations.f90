module m
type :: total
  integer :: value
end type
interface assignment(=)
  module procedure assign
end interface
interface operator(.measure.)
  module procedure measure
end interface
interface operator(-)
  module procedure minus
end interface
interface run
  module procedure work, quiet
end interface
contains
integer function minus(arg)
type(total), intent(in) :: arg
minus = -arg%value
end function
subroutine work(x,key)
integer, intent(in) :: x(3), key
!$fort observe(x)
end subroutine
subroutine quiet(x,key)
integer, intent(in) :: x(3)
type(total), intent(in) :: key
end subroutine
integer function measure(x)
integer, intent(in) :: x(3)
!$fort observe(x)
measure = sum(x)
end function
subroutine assign(result,x)
type(total), intent(out) :: result
integer, intent(in) :: x(3)
result%value = measure(x)
end subroutine
subroutine choose(y,z,w)
integer, intent(in) :: y(3), z(3), w(3)
type(total) :: result
result = y
call run(w,-result)
result%value = .measure. z
end subroutine
end module
