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
real(8), allocatable :: u(:), w(:)
contains
subroutine interpolate(points)
  type(point), allocatable, intent(in) :: points(:)
  integer :: i, j
  real(8) :: s
  do i = 1, size(points)
    s = 0
    do j = 1, points(i)%n
      s = s + points(i)%ip(j)%coef * u(points(i)%ip(j)%xi)
    end do
    w(i) = s
  end do
end subroutine
subroutine step(v)
  real(8), intent(in) :: v
  type(point), allocatable :: a(:)
  call build(a, v)
  call interpolate(a)
end subroutine
subroutine build(t, v)
  type(point), allocatable, intent(inout) :: t(:)
  real(8), intent(in) :: v
  integer :: i
  allocate(t(3))
  do i = 1, 3
    t(i)%n = 1
    allocate(t(i)%ip(1))
    t(i)%ip(1) = stencil_point(i, v)
  end do
end subroutine
subroutine drive()
  !$fort enter
  call step(1.0d0)
  !$fort observe(w)
  print '(3f8.2)', w
  call step(2.0d0)
  !$fort leave
  print '(3f8.2)', w
end subroutine
end module
