module day5
  use utils, only: input_line, int_to_string, string_to_int
  implicit none
  private

  public :: solve1, solve2

  integer, parameter :: num = 1, mult = 2, div = 3, rep = 4, oct = 5, bksp = 6

  type :: button
    integer :: tag
    integer :: arg1 = 0, arg2 = 0
  end type button
contains

  pure function parse_button(token) result(b)
    character(*), intent(in) :: token
    type(button) :: b
    integer :: arrow_ind, arg1, arg2

    arrow_ind = index(token, "->")
    if (token == "oct") then
      b = button(oct)
    else if (token == "bksp") then
      b = button(bksp)
    else if (token(1:1) == "*") then
      read(token(2:), *) arg1
      b = button(mult, arg1)
    else if (token(1:1) == "/") then
      read(token(2:), *) arg1
      b = button(div, arg1)
    else if (arrow_ind /= 0) then
      read(token(:arrow_ind-1), *) arg1
      read(token(arrow_ind+2:), *) arg2
      b = button(rep, arg1, arg2)
    else
      read(token, *) arg1
      b = button(num, arg1)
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

  pure function exec_button(b, str) result(nstr)
    type(button), intent(in) :: b
    character(*), intent(in) :: str
    character(:), allocatable :: nstr
    character :: old, new
    integer :: i
    character(32) :: buf

    select case (b%tag)
    case (num)
      if (str == "0") then
        nstr = int_to_string(b%arg1)
      else
        nstr = str // int_to_string(b%arg1)
      end if
    case (mult)
      nstr = int_to_string(string_to_int(str) * b%arg1)
    case (div)
      nstr = int_to_string(string_to_int(str) / b%arg1)
    case (rep)
      old = int_to_string(b%arg1)
      new = int_to_string(b%arg2)
      nstr = str
      do i = 1, len(nstr)
        if (nstr(i:i) == old) nstr(i:i) = new
      end do
    case (oct)
      write(buf, "(O0)") string_to_int(str)
      nstr = trim(buf)
    case (bksp)
      if (len(str) == 1) then
        nstr = "0"
      else
        nstr = str(:len(str)-1)
      end if
    end select
  end function exec_button

  pure subroutine record_seen(seen, value)
    integer, allocatable, intent(inout) :: seen(:)
    integer, intent(in) :: value

    if (.not. any(seen == value)) seen = [seen, value]
  end subroutine record_seen

  subroutine solve1(lines)
    type(input_line), intent(in) :: lines(:)
    type(button), allocatable :: buttons(:)
    integer, allocatable :: seen(:)
    integer :: i, j, k
    character(:), allocatable :: str1, str2, str3

    buttons = parse_line(lines(1)%text)
    seen = [0]
    do i = 1, size(buttons)
      str1 = exec_button(buttons(i), "0")
      call record_seen(seen, string_to_int(str1))
      do j = 1, size(buttons)
        str2 = exec_button(buttons(j), str1)
        call record_seen(seen, string_to_int(str2))
        do k = 1, size(buttons)
          str3 = exec_button(buttons(k), str2)
          call record_seen(seen, string_to_int(str3))
        end do
      end do
    end do
    print "(I0)", sum(seen)
  end subroutine solve1

  subroutine solve2(lines)
    type(input_line), intent(in) :: lines(:)
    type(button), allocatable :: buttons(:)
    logical :: visited(0:9999)
    integer :: queue(size(visited)), head, tail, i, value
    character(:), allocatable :: str, nstr

    buttons = parse_line(lines(1)%text)
    visited = .false.
    visited(0) = .true.
    ! Makeshift queue as ring buffer
    head = 1
    tail = 1
    queue(1) = 0

    do while (head <= tail)
      str = int_to_string(queue(head))
      head = head + 1
      do i = 1, size(buttons)
        nstr = exec_button(buttons(i), str)
        if (len(nstr) > 4) cycle
        value = string_to_int(nstr)
        if (visited(value)) cycle
        visited(value) = .true.
        tail = tail + 1
        queue(tail) = value
      end do
    end do
    print "(I0)", sum([(value, value = 0, ubound(visited, 1))], mask=visited)
  end subroutine solve2
end module day5
