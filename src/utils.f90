module utils
  implicit none
  private
  public :: string_to_int, int_to_string, parse_grid

  type, public :: input_line
    character(:), allocatable :: text
  end type input_line

  ! Queue of integer vectors as a ring buffer
  type, public :: int_queue
    private
    integer, allocatable :: items(:, :)
    integer :: head, tail
  contains
    procedure :: init => init_queue
    procedure :: empty => queue_empty
    procedure :: push => enqueue
    procedure :: pop => dequeue
  end type int_queue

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

  pure function parse_grid(lines) result(grid)
    type(input_line), intent(in) :: lines(:)
    character(len=1) :: grid(size(lines), len(lines(1)%text))
    integer :: row, col

    do row = 1, size(grid, 1)
      do col = 1, size(grid, 2)
        grid(row, col) = lines(row)%text(col:col)
      end do
    end do
  end function parse_grid

  pure subroutine init_queue(self, capacity, width)
    class(int_queue), intent(inout) :: self
    integer, intent(in) :: capacity, width

    ! Leave one slot unused so head == tail always means empty.
    if (allocated(self%items)) deallocate(self%items)
    allocate(self%items(width, capacity + 1))
    self%head = 1
    self%tail = 1
  end subroutine init_queue

  pure logical function queue_empty(self)
    class(int_queue), intent(in) :: self

    queue_empty = self%head == self%tail
  end function queue_empty

  pure subroutine enqueue(self, item)
    class(int_queue), intent(inout) :: self
    integer, intent(in) :: item(:)
    integer :: next

    next = mod(self%tail, size(self%items, 2)) + 1
    if (next == self%head) error stop "Queue full"
    if (size(item) /= size(self%items, 1)) error stop "Wrong queue item width"
    self%items(:, self%tail) = item
    self%tail = next
  end subroutine enqueue

  pure subroutine dequeue(self, item)
    class(int_queue), intent(inout) :: self
    integer, intent(out) :: item(:)

    if (self%empty()) error stop "Queue empty"
    if (size(item) /= size(self%items, 1)) error stop "Wrong queue item width"
    item = self%items(:, self%head)
    self%head = mod(self%head, size(self%items, 2)) + 1
  end subroutine dequeue
end module utils
