module sgs
implicit none
integer, parameter :: knd = 8
contains
subroutine model(a, b)
real(knd), intent(in) :: a(:)
real(knd), intent(out) :: b(:)
integer :: i
do i = 1, size(a)
  call third(b(i), a(i))
end do
end subroutine
pure subroutine third(s, x)
real(knd), intent(out) :: s
real(knd), intent(in) :: x
integer, parameter :: wide = 8
real(wide), parameter :: pi_s = acos(-1._wide)
real(wide), parameter :: third_pi = pi_s / 3
s = real(cos(third_pi + x) + pi_s, knd)
end subroutine
end module
