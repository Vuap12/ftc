program compare_sweeps
  use m, only: tiled => sweep
  use m_joined, only: joined => sweep
  implicit none
  integer :: n, tn, cases

  cases = 0
  do n = 1, 12
    do tn = -3, n+2
      if (tn == 0) cycle
      call compare(n, tn)
      cases = cases + 1
    end do
  end do
  print '(i0)', cases

contains
  subroutine compare(n, tn)
    integer :: n, tn, i, j, k, t(n,n,n)
    real(8), dimension(0:n+1,0:n+1,0:n+1) :: u, x, expected

    do k = 0, n+1
      do j = 0, n+1
        do i = 0, n+1
          u(i,j,k) = 1 + i*i + 10*j*j + 100*k*k
        end do
      end do
    end do
    t = 0
    t(2::3,:,:) = 1
    x = -u
    expected = x
    call tiled(n, tn, expected, u, t)
    call joined(n, tn, x, u, t)
    if (any(x /= expected)) print '("n=",i0," tn=",i0)', n, tn
  end subroutine
end program
