module work
  integer :: a(10)
  interface run
    module procedure scalar, vector
  end interface
contains
  subroutine scalar(x, y)
    integer :: x, y
  end subroutine
  subroutine vector(x)
    integer :: x(:), i
    do i = 1, size(a)
      a(i) = x(i)
    end do
  end subroutine
  subroutine step()
    integer :: x
    dimension x(10)
    call run(x)
  end subroutine
end module
