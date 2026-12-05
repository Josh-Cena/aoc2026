module utils
  implicit none
  private
  public :: string_to_int, int_to_string

  type, public :: input_line
    character(:), allocatable :: text
  end type input_line

contains
  elemental integer function string_to_int(str) result(number)
    character(*), intent(in) :: str
    read(str, *) number
  end function string_to_int

  pure function int_to_string(number) result(str)
    integer, intent(in) :: number
    character(:), allocatable :: str
    character(range(number) + 2) :: buffer

    write(buffer, "(I0)") number
    str = trim(buffer)
  end function int_to_string
end module utils
