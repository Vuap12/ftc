module table_mod
implicit none
type stencil_point
  integer :: xi
  real(8) :: coef
end type
type point
  integer :: n
  type(stencil_point), allocatable :: ip(:)
end type
type(point), allocatable :: points(:)
real(8), allocatable :: u(:), w(:)
end module
module walls
use table_mod, only: points, u, w
implicit none
contains
pure real(8) function interp(p) result(s)
  use table_mod, only: pts => points
  integer, intent(in) :: p
  integer :: j
  s = 0
  do j = 1, pts(p)%n
    s = s + pts(p)%ip(j)%coef * u(pts(p)%ip(j)%xi)
  end do
end function
subroutine interpolate()
  integer :: i
  do i = 1, size(points)
    w(i) = interp(i)
  end do
end subroutine
end module
