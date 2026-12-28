module constructs
  implicit none
contains
  subroutine where_construct(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    where (b > 0)
      a = b
    end where
  end subroutine where_construct

  subroutine elsewhere_branches(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    where (b > 1)
      a = b
      a(:, 1:n) = &
        a(:, 1:n) + 1
    elsewhere (b > 0)
      a = 2 * b
    elsewhere
      a = 0
    end where
  end subroutine elsewhere_branches

  subroutine where_in_if(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    if (n > 1) then
      where (b > 0)
        a = b
      end where
    end if
  end subroutine where_in_if

  subroutine forall_construct(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i
    forall (i = 1:n)
      a(1:n, i) = b(1:n, i)
    end forall
  end subroutine forall_construct

  subroutine forall_statement(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i
    forall (i = 1:n) a(1:n, i) = b(1:n, i)
  end subroutine forall_statement

  subroutine forall_statement_in_if(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i
    if (n > 1) forall (i = 1:n) a(1:n, i) = b(1:n, i)
  end subroutine forall_statement_in_if

  subroutine where_in_forall(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i
    forall (i = 1:n)
      where (b(:, i) > 0)
        a(:, i) = b(:, i)
      end where
      where (b(:, i) < 0) a(:, i) = -b(:, i)
    end forall
  end subroutine where_in_forall

  subroutine statements_in_constructs(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i, j
    where (b > 0)
      where (b > 1) a = b
    end where
    forall (i = 1:n)
      forall (j = 1:n) a(j:n, i) = b(j:n, i)
    end forall
  end subroutine statements_in_constructs

  subroutine reductions_in_where(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    where (b > 0)
      a = b * sum(b); a = b
      a = b * sum(b(1:3, 1))
      a = spread(sum(b, dim=1), 1, n)
    end where
  end subroutine reductions_in_where

  subroutine reduction_in_forall_statement(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i
    forall (i = 1:n) a(1:n, i) = b(1:n, i) * sum(b(:, i))
  end subroutine reduction_in_forall_statement

  subroutine beside_nest(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: j, k
    do j = 1, n
      do k = 1, n
        a(k, j) = -b(k, j)
      end do
      where (b(:, j) > 0)
        a(:, j) = b(:, j)
      end where
      where (b(1:3, j) > 0)
        a(1:3, j) = b(1:3, j)
      end where
      where (b(1:n, j) > 0)
        a(1:n, j) = b(1:n, j)
      end where
    end do
  end subroutine beside_nest

  subroutine beside_nest_and_call(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: j, k
    do j = 1, n
      call negate(a(1, j))
      do k = 2, n
        a(k, j) = -b(k, j)
      end do
      where (b(1:n, j) > 0)
        a(1:n, j) = b(1:n, j)
      end where
    end do
  end subroutine beside_nest_and_call

  subroutine negate(value)
    integer, intent(inout) :: value
    value = -value
  end subroutine negate
end module constructs
