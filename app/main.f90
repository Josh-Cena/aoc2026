program main
  use day1, only: day1_solve1 => solve1, day1_solve2 => solve2
  use day2, only: day2_solve1 => solve1, day2_solve2 => solve2
  use day3, only: day3_solve1 => solve1, day3_solve2 => solve2
  use day4, only: day4_solve1 => solve1, day4_solve2 => solve2
  use day5, only: day5_solve1 => solve1, day5_solve2 => solve2
  use day6, only: day6_solve1 => solve1, day6_solve2 => solve2
  use day7, only: day7_solve1 => solve1, day7_solve2 => solve2
  use day8, only: day8_solve1 => solve1, day8_solve2 => solve2
  use day9, only: day9_solve1 => solve1, day9_solve2 => solve2
  use day10, only: day10_solve1 => solve1, day10_solve2 => solve2
  use day11, only: day11_solve1 => solve1, day11_solve2 => solve2
  use day12, only: day12_solve1 => solve1, day12_solve2 => solve2
  use utils, only: input_line
  implicit none

  character(:), allocatable :: arg, day, part, name, path, contents
  character(*), parameter :: lf = achar(10)
  character(*), parameter :: whitespace = " " // achar(9) // lf // achar(11) // achar(12) // achar(13)
  type(input_line), allocatable :: lines(:)
  procedure(day1_solve1), pointer :: solve
  integer :: arg_length, unit, file_size, first, last, i, n

  call get_command(length=arg_length)
  allocate(character(arg_length) :: arg)
  call get_command_argument(1, arg, length=arg_length)
  day = arg(:arg_length)
  call get_command_argument(2, arg, length=arg_length)
  part = arg(:arg_length)
  name = "real"
  if (command_argument_count() == 3) then
    call get_command_argument(3, arg, length=arg_length)
    name = arg(:arg_length)
  end if

  select case (day // "/" // part)
  case ("1/1")
    solve => day1_solve1
  case ("1/2")
    solve => day1_solve2
  case ("2/1")
    solve => day2_solve1
  case ("2/2")
    solve => day2_solve2
  case ("3/1")
    solve => day3_solve1
  case ("3/2")
    solve => day3_solve2
  case ("4/1")
    solve => day4_solve1
  case ("4/2")
    solve => day4_solve2
  case ("5/1")
    solve => day5_solve1
  case ("5/2")
    solve => day5_solve2
  case ("6/1")
    solve => day6_solve1
  case ("6/2")
    solve => day6_solve2
  case ("7/1")
    solve => day7_solve1
  case ("7/2")
    solve => day7_solve2
  case ("8/1")
    solve => day8_solve1
  case ("8/2")
    solve => day8_solve2
  case ("9/1")
    solve => day9_solve1
  case ("9/2")
    solve => day9_solve2
  case ("10/1")
    solve => day10_solve1
  case ("10/2")
    solve => day10_solve2
  case ("11/1")
    solve => day11_solve1
  case ("11/2")
    solve => day11_solve2
  case ("12/1")
    solve => day12_solve1
  case ("12/2")
    solve => day12_solve2
  case default
    print '(a)', "Day not implemented"
    stop
  end select

  path = "inputs/day" // day // "/" // name // ".txt"
  open(newunit=unit, file=path, status="old", action="read", access="stream", form="unformatted")
  inquire(unit=unit, size=file_size)
  allocate(character(file_size) :: contents)
  read(unit) contents
  close(unit)

  ! Trim the whole input so whitespace inside individual lines is preserved.
  first = max(1, verify(contents, whitespace))
  last = verify(contents, whitespace, back=.true.)
  n = 1
  do i = first, last
    if (contents(i:i) == lf) n = n + 1
  end do
  allocate(lines(n))

  n = 1
  do i = first, last
    if (contents(i:i) /= lf) cycle
    lines(n)%text = contents(first:i-1)
    n = n + 1
    first = i + 1
  end do
  lines(n)%text = contents(first:last)
  call solve(lines)

end program main
