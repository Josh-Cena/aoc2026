module day3
  use utils, only: input_line
  implicit none
  private

  public :: solve1, solve2
contains

  pure function parse_grid(lines) result(grid)
    type(input_line), intent(in) :: lines(:)
    logical :: grid(size(lines), len(lines(1)%text))
    integer :: row, col

    do row = 1, size(grid, 1)
      do col = 1, size(grid, 2)
        grid(row, col) = lines(row)%text(col:col) == '#'
      end do
    end do
  end function parse_grid

  subroutine solve1(lines)
    type(input_line), intent(in) :: lines(:)
    logical, allocatable :: grid(:, :)
    integer :: row, col, w, count

    grid = parse_grid(lines)
    count = 0
    do row = 1, size(grid, 1)
      do col = 1, size(grid, 2)
        if (.not. grid(row, col)) cycle
        do w = 1, min(size(grid, 1) - row, size(grid, 2) - col)
          if (grid(row + w, col) .and. &
            grid(row, col + w) .and. &
            grid(row + w, col + w)) then
            count = count + 1
          end if
        end do
      end do
    end do
    print "(I0)", count
  end subroutine solve1

  subroutine solve2(lines)
    type(input_line), intent(in) :: lines(:)
    logical, allocatable :: grid(:, :)
    integer :: row, col, w1, w2, count

    grid = parse_grid(lines)
    count = 0
    do row = 1, size(grid, 1)
      do col = 1, size(grid, 2)
        if (.not. grid(row, col)) cycle
        do w1 = 1, min(size(grid, 1) - row, size(grid, 2) - col)
          do w2 = 0, min(col - 1, size(grid, 1) - row - w1)
            if (grid(row + w1, col - w2) .and. &
              grid(row + w2, col + w1) .and. &
              grid(row + w1 + w2, col + w1 - w2)) then
              count = count + 1
            end if
          end do
        end do
      end do
    end do
    print "(I0)", count
  end subroutine solve2
end module day3
