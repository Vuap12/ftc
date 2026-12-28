module m
implicit none (type, external)
contains
subroutine fill(x, a)
  real, intent(inout) :: x(:), a(:)
  contiguous :: x, a
  integer :: i
  do i = 1, size(x)
    x(i) = 2
  end do
  call update(values=x)
  do i = 1, size(x)
    a(i) = x(i)
  end do
end subroutine

subroutine update(values)
  real, intent(inout) :: values(..)
  integer :: i
  select rank (v => values)
  rank (1)
    do i = 1, size(v)
      v(i) = v(i) + 1
    end do
  end select
end subroutine
end module
