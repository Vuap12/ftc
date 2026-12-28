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

  subroutine where_outside(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    where (b > 0)
      a = b * sum(b)
    end where
  end subroutine where_outside

  subroutine forall_outside(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i
    forall (i = 1:n)
      a(i, 1) = sum(b(:, i))
    end forall
  end subroutine forall_outside

  subroutine where_beside_nest(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i, j
    do j = 1, n
      call negate(a(1, j))
      do i = 2, n
        a(i, j) = b(i, j)
      end do
      where (b(:, j) > 0)
        a(:, j) = a(:, j) + sum(b(:, j))
      end where
    end do
  end subroutine where_beside_nest

  subroutine if_outside(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    if (b(1, 1) > 0) then
      a(1, 1) = sum(b)
    end if
  end subroutine if_outside

  subroutine section_beside_nest(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i, j
    do j = 1, n
      do i = 1, n
        a(i, j) = -b(i, j)
      end do
      where (b(:, j) > 0)
        a(1:n, j) = 2 * b(1:n, j)
      end where
    end do
  end subroutine section_beside_nest

  subroutine maximum_beside_nest(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    real :: r(n, n)
    integer :: i, j
    r = b
    do j = 1, n
      do i = 1, n
        a(i, j) = -b(i, j)
      end do
      where (b(:, j) > 0)
        a(:, j) = int(maxval(r(:, j)))
      end where
    end do
  end subroutine maximum_beside_nest

  subroutine where_in_if(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    if (b(1, 1) > 0) then
      where (b > 0)
        a = b * sum(b)
      end where
    end if
  end subroutine where_in_if

  subroutine negate(value)
    integer, intent(inout) :: value
    value = -value
  end subroutine negate
end module masked
