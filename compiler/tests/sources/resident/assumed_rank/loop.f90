module m
implicit none
contains
subroutine fill(x, y)
  real, contiguous, intent(inout) :: x(..), y(:)
  integer :: i
  select rank (v => x)
  rank (1)
    do i = 1, size(v)
      call triple(v)
      y(i) = v(i)
    end do
  end select
end subroutine
subroutine triple(z)
  real, contiguous, intent(inout) :: z(:)
  integer :: i
  do i = 1, size(z)
    z(i) = 3 * z(i)
  end do
end subroutine
end module
