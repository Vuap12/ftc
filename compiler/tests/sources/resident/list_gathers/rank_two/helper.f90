module walls
implicit none
type stencil_point
  integer :: xi
  real(8) :: coef
end type
type point
  integer :: n
  type(stencil_point), allocatable :: ip(:)
end type
type(point), allocatable :: points(:, :)
real(8), allocatable :: u(:), w(:, :)
contains
pure real(8) function interp(p, q) result(s)
  integer, intent(in) :: p, q
  integer :: j
  s = 0
  do j = 1, points(p, q)%n
    s = s + points(p, q)%ip(j)%coef * u(points(p, q)%ip(j)%xi)
  end do
end function
subroutine interpolate()
  integer :: i, k
  do k = 1, size(points, 2)
    do i = 1, size(points, 1)
      w(i, k) = interp(i, k)
    end do
  end do
end subroutine
end module
