module day5
  use utils, only: input_line, int_to_string, string_to_int, int_queue
  implicit none
  private

  public :: solve1, solve2

  integer, parameter :: app = 1, mult = 2, div = 3, rep = 4, oct = 5, bksp = 6

  type :: button
    integer :: kind
    integer :: arg = 0
    character :: digit1 = "0", digit2 = "0"
  end type button

  type :: screen
    integer :: num
    character(:), allocatable :: str
  end type screen
contains

  pure function parse_button(token) result(b)
    character(*), intent(in) :: token
    type(button) :: b
    integer :: arrow_ind, arg
    character :: digit1, digit2

    arrow_ind = index(token, "->")
    if (token == "oct") then
      b = button(oct)
    else if (token == "bksp") then
      b = button(bksp)
    else if (token(1:1) == "*") then
      read(token(2:), *) arg
      b = button(mult, arg)
    else if (token(1:1) == "/") then
      read(token(2:), *) arg
      b = button(div, arg)
    else if (arrow_ind /= 0) then
      b = button(rep, 0, token(:arrow_ind-1), token(arrow_ind+2:))
    else
      read(token, *) arg
      b = button(app, arg)
    end if
  end function parse_button

  pure function parse_line(text) result(buttons)
    character(*), intent(in) :: text
    type(button), allocatable :: buttons(:)
    integer :: i, j, n
    character(:), allocatable :: line

    line = text // " "
    n = count([(line(j:j) == "[", j = 1, len(line))])
    allocate(buttons(n))

    i = 1
    n = 0
    do j = 1, len(line)
      if (line(j:j) /= " ") cycle
      if (i < j) then
        n = n + 1
        buttons(n) = parse_button(line(i + 1:j - 2))
      end if
      i = j + 1
    end do
  end function parse_line

  pure type(screen) function exec_button(b, cur) result(next)
    type(button), intent(in) :: b
    type(screen), intent(in) :: cur
    integer :: i
    character(8) :: buf

    select case (b%kind)
    case (app)
      next%num = cur%num * 10 + b%arg
      next%str = int_to_string(next%num)
    case (mult)
      next%num = cur%num * b%arg
      next%str = int_to_string(next%num)
    case (div)
      next%num = cur%num / b%arg
      next%str = int_to_string(next%num)
    case (rep)
      next%str = cur%str
      do i = 1, len(next%str)
        if (next%str(i:i) == b%digit1) next%str(i:i) = b%digit2
      end do
      next%num = string_to_int(next%str)
    case (oct)
      write(buf, "(O0)") cur%num
      next%str = trim(buf)
      next%num = string_to_int(next%str)
    case (bksp)
      next%num = cur%num / 10
      next%str = int_to_string(next%num)
    end select
  end function exec_button

  subroutine solve1(lines)
    type(input_line), intent(in) :: lines(:)
    type(button), allocatable :: buttons(:)
    logical :: seen(0:999)
    integer :: i, j, k
    type(screen) :: s1, s2, s3

    buttons = parse_line(lines(1)%text)
    seen = .false.
    seen(0) = .true.
    do i = 1, size(buttons)
      s1 = exec_button(buttons(i), screen(0, "0"))
      seen(s1%num) = .true.
      do j = 1, size(buttons)
        s2 = exec_button(buttons(j), s1)
        seen(s2%num) = .true.
        do k = 1, size(buttons)
          s3 = exec_button(buttons(k), s2)
          seen(s3%num) = .true.
        end do
      end do
    end do
    print "(I0)", sum([(i, i = 0, 999)], mask=seen)
  end subroutine solve1

  subroutine solve2(lines)
    type(input_line), intent(in) :: lines(:)
    type(button), allocatable :: buttons(:)
    logical :: seen(0:9999)
    type(int_queue) :: q
    integer :: cur(1), i
    type(screen) :: s, ns

    buttons = parse_line(lines(1)%text)
    seen = .false.
    seen(0) = .true.
    call q%init(size(seen), width=1)
    call q%push([0])

    do while (.not. q%empty())
      call q%pop(cur)
      s = screen(cur(1), int_to_string(cur(1)))
      do i = 1, size(buttons)
        ns = exec_button(buttons(i), s)
        if (ns%num > 9999) cycle
        if (seen(ns%num)) cycle
        seen(ns%num) = .true.
        call q%push([ns%num])
      end do
    end do
    print "(I0)", sum([(i, i = 0, 9999)], mask=seen)
  end subroutine solve2
end module day5
