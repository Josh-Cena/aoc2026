module day2
  use utils, only: input_line
  implicit none
  private

  public :: solve1, solve2
contains

  pure integer function distance(from, to)
    integer, intent(in) :: from, to
    distance = modulo(to - from - 1, 6) + 1
  end function distance

  subroutine solve1(lines)
    type(input_line), intent(in) :: lines(:)
    character(:), allocatable :: prog
    integer :: i, prog_i, forward, cur

    cur = 1
    forward = 0
    prog = lines(1)%text

    do i = 1, len(prog)
      prog_i = index("roygbv", prog(i:i))
      forward = forward + distance(cur, prog_i)
      cur = prog_i
    end do

    print "(I0)", forward
  end subroutine solve1

  subroutine solve2(lines)
    type(input_line), intent(in) :: lines(:)
    character(:), allocatable :: prog
    integer :: i, prog_i, counts(6), forward, last, cur

    prog = lines(1)%text
    counts = 0
    forward = 0
    last = 1

    do i = 1, len(prog)
      prog_i = index("roygbv", prog(i:i))
      counts(prog_i) = counts(prog_i) + 1
    end do
    do i = 1, 6
      ! Iterate: 1, 6, 5, 4, 3, 2
      cur = modulo(1 - i, 6) + 1
      if (counts(cur) > 0) then
        forward = forward + distance(last, cur) + (counts(cur) - 1) * 6
        last = cur
      end if
    end do

    print "(I0)", forward
  end subroutine solve2
end module day2
