module forwarding
implicit none
contains
subroutine update(x)
  real, contiguous, intent(inout) :: x(..)
  integer :: i
  select rank (v => x)
  rank (1)
    call triple(v)
    do i = 1, size(v)
      v(i) = v(i) + 1
    end do
  end select
end subroutine

subroutine triple(z)
  real, contiguous, intent(inout) :: z(:)
  integer :: i
  do i = 1, size(z)
    z(i) = z(i) * 3
  end do
end subroutine
end module
