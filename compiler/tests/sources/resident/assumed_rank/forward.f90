module forwarding
implicit none
contains
subroutine update(x)
  real, contiguous, intent(inout) :: x(..)
  integer :: i
  v: select rank (v => x)
  rank (1) v
    call triple(v)
    go to 20
20  do i = 1, size(v)
      v(i) = v(i) + 1
    end do
  end select v
end subroutine

subroutine triple(z)
  real, contiguous, intent(inout) :: z(:)
  integer :: i
  do i = 1, size(z)
    z(i) = z(i) * 3
  end do
end subroutine
end module
