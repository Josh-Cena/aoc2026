module day8
  use utils, only: input_line
  use iso_fortran_env, only: int64, real64
  implicit none
  private

  public :: solve1, solve2
contains

  function sequence_at(seq_len, idx) result(reduced_idx)
    integer(int64), intent(in) :: seq_len, idx
    integer(int64) :: reduced_idx, offset, step

    reduced_idx = idx
    do while (reduced_idx > seq_len)
      offset = reduced_idx - seq_len
      ! Smallest step such that offset <= step*(step+1)/2
      ! => step^2 + step - 2*offset >= 0
      ! => (step + 1/2)^2 >= 1/4 + 2*offset
      ! => step >= sqrt(1/4 + 2*offset) - 1/2
      step = ceiling((sqrt(1 + 8.0_real64 * offset) - 1) / 2, kind=int64)
      reduced_idx = step * (step + 1) / 2 + step - offset
    end do
  end function

  function get_password(seed, pwd_start, pwd_length) result(password)
    character(*), intent(in) :: seed
    integer(int64), intent(in) :: pwd_start
    integer, intent(in) :: pwd_length
    character(:), allocatable :: password
    integer(int64) :: i, seed_pos

    allocate(character(pwd_length) :: password)
    do i = 1, pwd_length
      seed_pos = sequence_at(len(seed, kind=int64), pwd_start + (i - 1))
      password(i:i) = seed(seed_pos:seed_pos)
    end do
  end function get_password

  subroutine solve1(lines)
    type(input_line), intent(in) :: lines(:)
    character(:), allocatable :: seed
    integer(int64) :: pwd_start
    integer :: pwd_length

    seed = lines(1)%text(7:)
    read(lines(2)%text(17:), *) pwd_start
    read(lines(3)%text(18:), *) pwd_length

    print "(a)", get_password(seed, pwd_start, pwd_length)
  end subroutine solve1

  subroutine solve2(lines)
    type(input_line), intent(in) :: lines(:)
    character(:), allocatable :: seed
    integer(int64) :: pwd_start
    integer :: pwd_length

    seed = lines(1)%text(7:)
    read(lines(2)%text(17:), *) pwd_start
    read(lines(3)%text(18:), *) pwd_length

    print "(a)", get_password(seed, pwd_start + 100000000000000_int64, pwd_length)
  end subroutine solve2
end module day8
