module masked
  implicit none
  integer, parameter :: knd = kind(1.0d0)
  real(knd), allocatable :: p(:,:,:), z(:,:,:), phi(:,:,:), stages(:,:,:,:)
  logical :: saved(3) = .false.
contains
  subroutine solve(stage)
    integer, intent(in) :: stage
    integer :: i, j, k
    p = z
    if (saved(stage)) phi = stages(:,:,:,stage)
    do k = 1, size(p, 3)
      do j = 1, size(p, 2)
        do i = 1, size(p, 1)
          p(i,j,k) = 2 * p(i,j,k)
        end do
      end do
    end do
  end subroutine
end module
