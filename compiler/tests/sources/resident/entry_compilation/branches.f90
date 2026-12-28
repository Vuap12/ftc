module sgs
implicit none
integer, parameter :: knd = 8
contains
subroutine model(visc, strain, n, m)
integer, intent(in) :: n, m
real(knd), intent(inout) :: visc(n, m)
real(knd), intent(in) :: strain(n, m)
real(knd) :: d
integer :: i, j
do j = 1, m  !$fort private(i, j, d)
  do i = 1, n
    if (strain(i, j) > 0) then
      d = strain(i, j) ** 2
      d = max(1._knd, d)
    else
      d = 0
    end if
    visc(i, j) = visc(i, j) + d
  end do
end do
end subroutine
end module
