module utils
  implicit none
  private
  public :: parse_int

  type, public :: input_line
    character(:), allocatable :: text
  end type input_line

contains
  elemental integer function parse_int(line) result(number)
    type(input_line), intent(in) :: line
    read(line%text, *) number
  end function parse_int
end module utils
