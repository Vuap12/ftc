module associate
  implicit none
contains
  subroutine sections(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    associate (c => b)
      a(:, 1) = c(:, 1)
      a(:, 2) = c(:, 2)
    end associate
  end subroutine sections

  subroutine whole(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    associate (c => b)
      a = c
    end associate
    a = a + b
  end subroutine whole

  subroutine reduction(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    associate (c => b)
      a(1, 1) = sum(c)
    end associate
  end subroutine reduction

  subroutine nested(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    associate (c => b)
      associate (d => a)
        d = c
      end associate
    end associate
  end subroutine nested

  subroutine continued(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    associate (c => b, &
        d => a)
      d = c
    end associate
  end subroutine continued

  subroutine where_construct(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    associate (c => b)
      where (c > 0)
        a = c
      end where
    end associate
  end subroutine where_construct

  subroutine forall_statement(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i
    associate (c => b)
      forall (i = 1:n) a(:, i) = c(:, i)
    end associate
  end subroutine forall_statement

  subroutine conditional_where(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    associate (c => b)
      if (n > 1) where (c > 0) a = c
    end associate
  end subroutine conditional_where

  subroutine no_associate_name(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    associate (c => b)
      a = 2 * b
    end associate
  end subroutine no_associate_name

  subroutine after_element(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    associate (c => b)
      a(1, 1) = 0
      a = c
    end associate
  end subroutine after_element

  subroutine after_comment(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    associate (c => b)
      ! Copies every element.
      a = c
    end associate
  end subroutine after_comment

  subroutine in_loop(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i
    do i = 1, n
      associate (c => b)
        a(1, 1) = sum(c)
      end associate
    end do
  end subroutine in_loop

  subroutine comment_in_loop(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i
    do i = 1, n
      associate (c => b)
        ! Adds every element.
        a(1, 1) = sum(c)
      end associate
    end do
  end subroutine comment_in_loop

  subroutine nested_in_loop(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i
    do i = 1, n
      associate (c => b)
        associate (d => a)
          d(1, 1) = sum(c)
        end associate
      end associate
    end do
  end subroutine nested_in_loop

  subroutine continued_in_loop(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i
    do i = 1, n
      associate (c => b, &
          d => a)
        d(1, 1) = sum(c)
      end associate
    end do
  end subroutine continued_in_loop

  subroutine no_associate_name_in_loop(a, b, n)
    integer, intent(in) :: n, b(n, n)
    integer, intent(inout) :: a(n, n)
    integer :: i
    do i = 1, n
      associate (c => b)
        a(1, 1) = sum(b)
      end associate
    end do
  end subroutine no_associate_name_in_loop
end module associate
