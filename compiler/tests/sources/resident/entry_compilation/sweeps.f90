module sweeps
integer :: nx
contains
subroutine both(a, b)
real(8), intent(inout) :: a(:), b(:)
integer :: i

do i = 1, nx
  a(i) = a(i) + 1
end do
do i = 2, nx
  b(i) = b(i-1) + a(i)
end do
end subroutine
subroutine last(a)
real(8), intent(inout) :: a(:)
integer :: i
do i = 1, nx
  a(i) = 3 * a(i)
end do
end subroutine
subroutine other(a)
real(8), intent(inout) :: a(:)
integer :: i
do i = 1, nx
  a(i) = a(i) / 2
end do
end subroutine
end module
