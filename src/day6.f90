module day6
  use utils, only: input_line
  implicit none
  private

  public :: solve1, solve2

  type :: vertex
    integer, allocatable :: neighbors(:)
  end type vertex
contains

  subroutine parse_graph(lines, graph)
    type(input_line), intent(in) :: lines(:)
    type(vertex), allocatable, intent(out) :: graph(:)
    type(vertex) :: outgoing(size(lines))
    integer :: sources(size(lines)), max_id, dash_idx, n, i, j, u, v
    character(:), allocatable :: line

    max_id = 0
    do i = 1, size(lines)
      line = lines(i)%text
      dash_idx = index(line, "-")
      read(line(:dash_idx-1), *) sources(i)
      n = 1 + count([(line(j:j) == ",", j = dash_idx + 1, len(line))])
      allocate(outgoing(i)%neighbors(n))
      read(line(dash_idx+1:), *) outgoing(i)%neighbors
      max_id = max(max_id, sources(i), maxval(outgoing(i)%neighbors))
    end do

    allocate(graph(max_id))
    do u = 1, max_id
      allocate(graph(u)%neighbors(0))
    end do
    do i = 1, size(lines)
      if (.not. allocated(outgoing(i)%neighbors)) cycle
      u = sources(i)
      do j = 1, size(outgoing(i)%neighbors)
        v = outgoing(i)%neighbors(j)
        graph(u)%neighbors = [graph(u)%neighbors, v]
        graph(v)%neighbors = [graph(v)%neighbors, u]
      end do
    end do
  end subroutine parse_graph

  function layout_grid(graph) result(grid)
    type(vertex), intent(in) :: graph(:)
    integer, allocatable :: grid(:, :), candidates(:)
    integer :: degree(size(graph)), top_row(size(graph)), u, v, boundary_degree, width, height, col, row
    logical :: figured_out(size(graph))

    degree = [(size(graph(u)%neighbors), u = 1, size(graph))]
    u = findloc(degree, 2, dim=1)

    figured_out = .false.
    ! Figure out the top row
    do width = 1, size(graph)
      top_row(width) = u
      figured_out(u) = .true.
      ! This is the other corner
      if (width > 1 .and. degree(u) == 2) exit
      ! Among all neighbors that aren't figured out, use the one with the
      ! smallest degree (3 = edge, 2 = corner)
      ! For the first corner there will be 2 neighbors both with degree 3
      ! So pick the one with smaller ID
      candidates = pack(graph(u)%neighbors, .not. figured_out(graph(u)%neighbors))
      u = minval(candidates, mask=degree(candidates) == minval(degree(candidates)))
    end do

    height = count(degree > 0) / width
    allocate(grid(width, height))
    grid(:, 1) = top_row(:width)

    do row = 2, height
      do col = 1, width
        u = grid(col, row-1)
        candidates = pack(graph(u)%neighbors, .not. figured_out(graph(u)%neighbors))
        if (size(candidates) /= 1) error stop "Expected exactly 1 neighbor not figured out"
        v = candidates(1)
        grid(col, row) = v
        figured_out(v) = .true.
      end do
    end do
  end function layout_grid

  subroutine solve1(lines)
    type(input_line), intent(in) :: lines(:)
    type(vertex), allocatable :: graph(:)
    integer, allocatable :: grid(:, :)
    integer :: middle(2)

    call parse_graph(lines(2:), graph)
    grid = layout_grid(graph)
    middle = shape(grid) / 2 + 1
    print "(I0)", grid(middle(1), middle(2))
  end subroutine solve1

  subroutine solve2(lines)
    type(input_line), intent(in) :: lines(:)
    type(vertex), allocatable :: graph(:)
    integer, allocatable :: grid(:, :)
    integer :: coord1(2), coord2(2), coord3(2), coord_p(2), np(2)
    integer :: coeffs(3, 2), target(3, 2), adj(3, 3)
    integer :: pid, det

    read(lines(1)%text, *) pid
    call parse_graph(lines(2:), graph)
    grid = layout_grid(graph)
    coord1 = findloc(grid, 1) ! This becomes 47,30
    coord2 = findloc(grid, 2) ! This becomes 29,59
    coord3 = findloc(grid, 3) ! This becomes 56,35
    coord_p = findloc(grid, pid)
    target(:, 1) = [47, 29, 56]
    target(:, 2) = [30, 59, 35]

    ! Find an affine transformation T(x, y) = (ax+by+c, dx+ey+f) such that:
    ! [ x1 y1 1 ]   [ a d ]   [ 47 30 ]
    ! [ x2 y2 1 ] * [ b e ] = [ 29 59 ]
    ! [ x3 y3 1 ]   [ c f ]   [ 56 35 ]
    ! Or: coords*coeffs = target
    ! Unfortunately... Fortran has no inv().
    ! So we just calculate it ourselves as inv(coords) = adj(coords) / det(coords)
    ! Therefore: coeffs = inv(coords) * target = adj * target / det
    associate (x1 => coord1(1), y1 => coord1(2), &
               x2 => coord2(1), y2 => coord2(2), &
               x3 => coord3(1), y3 => coord3(2))
      adj(1, :) = [y2 - y3, y3 - y1, y1 - y2]
      adj(2, :) = [x3 - x2, x1 - x3, x2 - x1]
      adj(3, :) = [x2*y3 - x3*y2, x3*y1 - x1*y3, x1*y2 - x2*y1]
    end associate
    det = sum(adj(3, :))

    coeffs = matmul(adj, target) / det
    np = matmul([coord_p, 1], coeffs)
    print "(I0, ',', I0)", np
  end subroutine solve2
end module day6
