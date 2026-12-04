module day4
  use utils, only: input_line
  implicit none
  private

  public :: solve1, solve2
contains

  elemental integer function shortest_period(line) result(n)
    type(input_line), intent(in) :: line
    integer :: i, j
    character :: expected, ch

    find_n: do n = 1, len(line%text) - 1
      do i = 1, n
        expected = line%text(i:i)
        do j = i + n, len(line%text), n
          ch = line%text(j:j)
          if (ch == "?") cycle
          if (expected == "?") then
            expected = ch
          else if (ch /= expected) then
            cycle find_n
          end if
        end do
      end do
      return
    end do find_n
    n = len(line%text)
  end function shortest_period

  subroutine solve1(lines)
    type(input_line), intent(in) :: lines(:)

    print "(I0)", sum(shortest_period(lines))
  end subroutine solve1

  subroutine solve2(lines)
    type(input_line), intent(in) :: lines(:)
    type(input_line) :: line
    integer :: i, total_length, offset, last

    total_length = sum([(len(lines(i)%text), i = 1, size(lines))])

    allocate(character(len=total_length) :: line%text)
    offset = 0
    do i = 1, size(lines)
      last = offset + len(lines(i)%text)
      line%text(offset + 1:last) = lines(i)%text
      offset = last
    end do
    print "(I0)", shortest_period(line)
  end subroutine solve2
end module day4
