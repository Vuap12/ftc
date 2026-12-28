program compare_sweeps
  use iso_fortran_env, only: output_unit
  use m, only: tiled => sweep
  use m_joined, only: joined => sweep
  implicit none
  integer :: n, tn

  do n = 1, 12
    do tn = -3, n+2
      if (tn == 0) cycle
      print '("n=",i0," tn=",i0)', n, tn
      flush(output_unit)
      call compare(n, tn)
    end do
  end do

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
    if (any(x /= expected)) error stop "joined and tiled sweeps differ"
  end subroutine
end program
