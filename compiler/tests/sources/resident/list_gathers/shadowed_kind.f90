module walls
use types, only: point, wp
implicit none
type(point), allocatable :: points(:)
real(8), allocatable :: u(:), w(:)
contains
pure real(8) function interp(p) result(s)
  integer, parameter :: wp = 4
  integer, intent(in) :: p
  integer :: j
  s = 0
  do j = 1, points(p)%n
    s = s + points(p)%ip(j)%coef * u(points(p)%ip(j)%xi)
  end do
end function
subroutine interpolate()
  integer :: i
  do i = 1, size(points)
    w(i) = interp(i)
  end do
end subroutine
end module
