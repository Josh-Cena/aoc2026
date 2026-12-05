module day1
  use utils, only: input_line, string_to_int
  implicit none
  private

  public :: solve1, solve2
contains

  subroutine solve1(lines)
    type(input_line), intent(in) :: lines(:)
    integer :: n, i, count(1000) = 0, top(3)
    logical :: available(1000)

    do i = 1, size(lines)
      n = string_to_int(lines(i)%text)
      count(n) = count(n) + 1
    end do
    available = count > 0
    do i = 1, 3
      top(i) = maxloc(count, dim=1, mask=available)
      available(top(i)) = .false.
    end do
    print "(I0)", product(top)
  end subroutine solve1

  subroutine solve2(lines)
    type(input_line), intent(in) :: lines(:)
    integer :: n, i, count(1000) = 0, top(3)
    logical :: available(1000)

    do i = 1, size(lines)
      n = string_to_int(lines(i)%text)
      count(n) = count(n) + 1
    end do
    available = count > 0
    do i = 1, 3
      top(i) = minloc(count, dim=1, mask=available)
      available(top(i)) = .false.
    end do
    print "(I0)", product(top)
  end subroutine solve2
end module day1
