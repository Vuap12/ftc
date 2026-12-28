! Loops that accumulate a maximum of the elements they also write.
module sweeps
  implicit none
contains
  subroutine read_first(x, s)
    real(8), contiguous, intent(inout) :: x(:)
    real(8), intent(inout) :: s
    integer :: i
    !$omp parallel do reduction(max:s)
    do i = 1, size(x)
      s = max(s, abs(x(i)))
      x(i) = x(i) + 1
    end do
    !$omp end parallel do
  end subroutine

  subroutine write_first(x, s)
    real(8), contiguous, intent(inout) :: x(:)
    real(8), intent(inout) :: s
    integer :: i
    !$omp parallel do reduction(max:s)
    do i = 1, size(x)
      x(i) = x(i) + 1
      s = max(s, abs(x(i)))
    end do
    !$omp end parallel do
  end subroutine

  subroutine mask_with_if(x, s)
    real(8), contiguous, intent(inout) :: x(:)
    real(8), intent(inout) :: s
    real(8) :: p
    integer :: i
    !$omp parallel do private(p) reduction(max:s)
    do i = 1, size(x)
      if (x(i) > 1) then
        p = 3 * x(i)
        s = max(s, p)
        x(i) = p
      else if (x(i) > 0) then
        x(i) = 0
      else
        x(i) = x(i) - 1
      end if
    end do
    !$omp end parallel do
  end subroutine

  subroutine mask_with_merge(x, s)
    real(8), contiguous, intent(inout) :: x(:)
    real(8), intent(inout) :: s
    integer :: i
    !$omp parallel do reduction(max:s)
    do i = 1, size(x)
      s = max(s, abs(x(i)))
      x(i) = merge(x(i) + 1, x(i), x(i) > 0)
    end do
    !$omp end parallel do
  end subroutine

  ! The second sweep keeps the maximum that the first supplies.
  subroutine sweep_twice(x, y, s)
    real(8), contiguous, intent(inout) :: x(:), y(:)
    real(8), intent(out) :: s
    integer :: i
    s = 0
    !$omp parallel do reduction(max:s)
    do i = 1, size(x)
      s = max(s, abs(x(i)))
      x(i) = x(i) + 1
    end do
    !$omp end parallel do
    !$omp parallel do reduction(max:s)
    do i = 1, size(y)
      s = max(s, abs(y(i)))
      y(i) = y(i) / 2
    end do
    !$omp end parallel do
  end subroutine
end module
