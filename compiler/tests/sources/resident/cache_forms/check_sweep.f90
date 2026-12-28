program check_sweep
  use m
  implicit none
  integer, parameter :: n = 6, widths(*) = [2, 3, 5, 7]
  integer :: t(n,n,n), i, j, k, trial
  real(8) :: x(0:n+1,0:n+1,0:n+1), u(0:n+1,0:n+1,0:n+1)

  do k = 0, n+1
    do j = 0, n+1
      do i = 0, n+1
        u(i,j,k) = 1 + i*i + 10*j*j + 100*k*k
      end do
    end do
  end do
  t = 0
  t(2,:,:) = 1
  do trial = 1, size(widths)
    x = -1
    !$fort enter
    call sweep(n, widths(trial), x, u, t)
    !$fort leave
    print '(36i8)', int(x(1:n,1:n,1:n))
  end do
  !$fort close
end program
