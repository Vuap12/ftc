module m
implicit none
contains
subroutine sweep(n, tn, x, u, t)
  integer :: n, tn, i, j, k, bi, bj, bk
  real(8) :: x(0:n+1,0:n+1,0:n+1), u(0:n+1,0:n+1,0:n+1), p
  integer :: t(n,n,n)
  !$omp parallel do private(i,j,k,p) collapse(3)
  do bk = 1, n, tn
    do bj = 1, n, tn
      do bi = 1, n, tn
        do k = bk, min(bk+tn-1,n)
          do j = bj, min(bj+tn-1,n)
            do i = bi+mod(bi+j+k-1,2), min(bi+tn-1,n), 2
              if (t(i,j,k) <= 0) then
                p = 2d0 * u(i,j,k)
                x(i,j,k) = p
              end if
            end do
          end do
        end do
      end do
    end do
  end do
  !$omp end parallel do
end subroutine
end module
