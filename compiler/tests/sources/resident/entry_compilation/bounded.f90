module m
contains
subroutine s(a, n)
real(8), intent(inout) :: a(:,:,:)
integer, intent(in) :: n(3)
integer :: i, j, k
do k = 1, n(3)
  do j = 1, n(2)
    do i = 1, n(1)
      a(i,j,k) = a(i,j,k) + 1
    end do
  end do
end do
end subroutine
end module
