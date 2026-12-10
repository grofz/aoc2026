module day2602_mod
  use parse_mod, only : string_t, read_strings
  implicit none
  private
  public day2602

  integer, parameter :: NCOLOURS = 6

contains
  subroutine day2602(file)
    character(len=*), intent(in) :: file

    type(string_t), allocatable :: lines(:)
    integer :: i
    lines = read_strings(file)
    do i=1,size(lines)
      call oneline(lines(i)%str, "02 Part 1:")
      call sort_string(lines(i)%str)
      call oneline(lines(i)%str, "02 Part 2:")
    end do
  end subroutine


  subroutine oneline(str, daytext)
    character(len=*), intent(in) :: str, daytext

    integer :: ans
    integer :: i

    ans = 0
    do i=1,len(str)
      associate(c2i=>color_to_index(str(i:i)), pos=>mod(ans,NCOLOURS))
        if (c2i > pos) then
          ans = ans + (c2i-pos)
        else
          ans = ans + NCOLOURS-(pos-c2i)
        end if
      end associate
    end do
    print '(a,1x,i0,l2)', daytext, ans, ans==3681 .or. ans ==5935
  end subroutine oneline


  pure integer function color_to_index(a) result(ind)
    character(len=1), intent(in) :: a

    select case(a)
    case("r") !red (r)
      ind = 0
    case("o") !orange (o)
      ind = 1
    case("y") !yellow (y) 
      ind = 2
    case("g") !green (g)
      ind = 3
    case("b") !blue (b)
      ind = 4
    case("v") !and violet (v)
      ind = 5
    case default
      error stop 'unknown colour'
    end select
  end function color_to_index


  pure integer function index_to_priority(ind)
    integer, intent(in) :: ind
    index_to_priority = mod(NCOLOURS - ind, NCOLOURS)
  end function


  subroutine sort_string(str)
    character(len=*), intent(inout) :: str

    integer :: i, n, j, tmp_prio
    character(len=1) :: tmp

    n = len(str)
    do i=2, n
      j = i-1
      tmp = str(i:i)
      tmp_prio = A(i)
      do while (j >= 1) 
        if (tmp_prio>=A(j)) exit
        str(j+1:j+1)=str(j:j)
        j = j-1
      end do
      str(j+1:j+1) = tmp
    end do
  contains
    integer function A(ii)
      integer, intent(in) :: ii
      A = index_to_priority(color_to_index(str(ii:ii)))
    end function
  end subroutine

end module
