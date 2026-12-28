module masked
  implicit none
contains
  subroutine where_section(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: j
    do j = 1, n
      where (b(1:n, j) > 0)
        a(1:n, j) = b(1:n, j)
      end where
    end do
  end subroutine where_section

  subroutine elsewhere_section(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: j
    do j = 1, n
      where (b(1:n, j) > 0)
        a(1:n, j) = b(1:n, j)
      elsewhere
        a(1:n, j) = -b(1:n, j)
      end where
    end do
  end subroutine elsewhere_section

  subroutine where_sum(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: j
    do j = 1, n
      where (b(:, j) > 0)
        a(:, j) = b(:, j) * sum(b(:, j))
      end where
    end do
  end subroutine where_sum

  subroutine forall_sum(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i, j
    do j = 1, n
      forall (i = 1:n)
        a(i, j) = sum(b(:, i))
      end forall
    end do
  end subroutine forall_sum

  subroutine forall_section(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i, j
    do j = 1, n
      forall (i = 1:n)
        a(1:i, i) = b(1:i, j)
      end forall
    end do
  end subroutine forall_section

  subroutine forall_where(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i, j
    do j = 1, n
      forall (i = 1:n)
        where (b(1:i, j) > 0)
          a(1:i, i) = b(1:i, j)
        end where
      end forall
    end do
  end subroutine forall_where

  subroutine where_statement(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: j
    do j = 1, n
      where (b(1:n, j) > 0) a(1:n, j) = b(1:n, j)
    end do
  end subroutine where_statement

  subroutine forall_statement(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i, j
    do j = 1, n
      forall (i = 1:n) a(1:i, i) = b(1:i, j)
    end do
  end subroutine forall_statement

  subroutine where_whole(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: j
    do j = 1, n
      where (b(:, j) > 0)
        a(:, j) = b(:, j)
      end where
    end do
  end subroutine where_whole

  subroutine if_construct(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: j
    do j = 1, n
      if (b(1, j) > 0) then
        a(1:n, j) = b(1:n, j)
      end if
    end do
  end subroutine if_construct

  subroutine if_statement(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: j
    do j = 1, n
      if (b(1, j) > 0) a(1:n, j) = b(1:n, j)
    end do
  end subroutine if_statement
end module masked
