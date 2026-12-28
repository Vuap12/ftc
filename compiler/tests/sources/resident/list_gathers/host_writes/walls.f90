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
type(point), allocatable :: points(:)
real(8), allocatable :: u(:), w(:)
integer :: limit, n_points
contains
subroutine interpolate()
  integer :: i, j
  real(8) :: s
  do i = 1, n_points
    s = 0
    do j = 1, limit
      s = s + points(i)%ip(j)%coef * u(points(i)%ip(j)%xi)
    end do
    w(i) = s
  end do
end subroutine
subroutine mutate_points()
  points(1)%ip(1)%coef = 3.0d0
end subroutine
subroutine drive()
  !$fort enter
  allocate(points(1)%ip(2))
  points(1)%ip(1) = stencil_point(1, 1.0d0)
  deallocate(points(1)%ip)
  allocate(points(1)%ip, source=[stencil_point(1, 7.0d0)])
  call mutate_points()
  !$fort leave
end subroutine
end module
