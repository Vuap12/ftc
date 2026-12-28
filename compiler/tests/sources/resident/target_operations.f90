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
contains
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
subroutine choose(y,z)
integer, intent(in) :: y(3), z(3)
type(total) :: result
result = y
result%value = .measure. z
end subroutine
end module
