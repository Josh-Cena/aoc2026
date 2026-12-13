module day7
  use utils, only: input_line
  use iso_fortran_env, only: real64
  implicit none
  private

  public :: solve1, solve2

  type :: linear_system
    real(real64), allocatable :: a(:, :), b(:, :)
  end type linear_system

  interface
    subroutine dgelsy(m, n, nrhs, a, lda, b, ldb, jpvt, rcond, rank, work, lwork, info)
      import :: real64
      integer, intent(in) :: m, n, nrhs, lda, ldb, lwork
      integer, intent(inout) :: jpvt(*)
      integer, intent(out) :: rank, info
      real(real64), intent(inout) :: a(lda, *), b(ldb, *)
      real(real64), intent(in) :: rcond
      real(real64), intent(out) :: work(*)
    end subroutine dgelsy
  end interface
contains

  function build_system(lines, target) result(system)
    type(input_line), intent(in) :: lines(:)
    character(*), intent(in) :: target
    type(linear_system) :: system
    ! Each instruction can at most introduce 3 names
    type(input_line) :: names(3 * size(lines))
    character(len=20) :: words(6)
    character(:), allocatable :: line
    integer :: cols(3, size(lines)), m, n, i, c1, c2, c3

    ! Put target first
    names(1)%text = target
    m = size(lines)
    n = 1
    cols = 0
    allocate(system%b(m, 2), source=0.0_real64)
    do i = 1, m
      ! End the input for "P is at X,Y" which is 5 words
      line = lines(i)%text // " /"
      read(line, *) words
      cols(1, i) = column_idx(words(1))
      select case (words(3))
      case ("at")
        read(words(4:5), *) system%b(i, :)
      case ("between")
        cols(2, i) = column_idx(words(4))
        cols(3, i) = column_idx(words(6))
      case default
        read(words(3:4), *) system%b(i, :)
        cols(2, i) = column_idx(words(6))
      end select
    end do

    allocate(system%a(m, n), source=0.0_real64)
    do i = 1, m
      c1 = cols(1, i)
      c2 = cols(2, i)
      c3 = cols(3, i)
      if (c2 == 0) then
        ! Absolute: x1 = b
        system%a(i, c1) = 1
      else if (c3 == 0) then
        ! Relative: x1 - x2 = b
        system%a(i, [c1, c2]) = [1, -1]
      else
        ! Between: 2*x1 - x2 - x3 = 0
        system%a(i, [c1, c2, c3]) = [2, -1, -1]
      end if
    end do
  contains
    integer function column_idx(name) result(id)
      character(*), intent(in) :: name
      do id = 1, n
        if (names(id)%text == name) return
      end do
      n = n + 1
      id = n
      names(id)%text = trim(name)
    end function column_idx
  end function build_system

  function solve_location(system) result(location)
    type(linear_system), intent(in) :: system
    integer :: location(2)
    real(real64), allocatable :: a(:, :), b(:, :), work(:)
    integer, allocatable :: pivot(:)
    integer :: m, n, mn, rank, lwork, info

    m = size(system%a, 1)
    n = size(system%a, 2)
    ! Need aliasing because it's modified in-place
    a = system%a
    allocate(b(n, 2), source=0.0_real64)
    b(:m, :) = system%b

    ! We don't actually need this, just need to pass them down for DGELSY
    allocate(pivot(n), source=0)
    mn = min(m, n)
    ! From docs:
    ! > The unblocked strategy requires that:
    ! >   LWORK >= MAX( MN+3*N+1, 2*MN+NRHS ),
    ! > where MN = min( M, N ).
    lwork = max(mn + 3*n + 1, 2*mn + 2)
    allocate(work(lwork))

    call dgelsy(m, n, 2, a, m, b, n, pivot, 1.0e-12_real64, rank, work, lwork, info)
    location = nint(b(1, :))
  end function solve_location

  subroutine solve1(lines)
    type(input_line), intent(in) :: lines(:)
    type(linear_system) :: system

    system = build_system(lines, "SHOVEL")
    print "(I0, ',', I0)", solve_location(system)
  end subroutine solve1

  subroutine solve2(lines)
    type(input_line), intent(in) :: lines(:)
    type(linear_system) :: system

    system = build_system(lines, "X")
    print "(I0, ',', I0)", solve_location(system)
  end subroutine solve2
end module day7
