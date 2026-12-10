module day2603_mod
  use parse_mod, only : string_t, read_pattern
  implicit none

  character(len=1), parameter :: TREE='#'
contains

  subroutine day2603(file)
    character(len=*), intent(in) :: file

    character(len=1), allocatable :: map(:,:)
    integer :: ans1, ans2, i, j, a

    map = read_pattern(file)
    ans1 = 0
    ans2 = 0
    do i=1,size(map,1)-1
      do j=1,size(map,2)-1
        if (map(i,j)/=TREE) cycle
        do a=1,max(size(map,1), size(map,2))
          ans1 = ans1 + count_square([i,j], a, map, 1)
          ans2 = ans2 + count_square([i,j], a, map, 2)
        end do
      end do
    end do
    print '("03 Part 1: ",i0,l2)', ans1, ans1== 387
    print '("03 Part 2: ",i0,l2)', ans2, ans2== 1916
  end subroutine day2603


  integer function count_square(pos, dist, map, part)
    integer, intent(in) :: pos(2), dist, part
    character(len=1), intent(in) :: map(:,:)

    integer :: right_top(2), left_bot(2), right_bot(2)
    integer :: i, n

    count_square = 0
    select case(part)
    case(1)
      n = 0
    case(2)
      n = dist-1
    case default
      error stop 'wrong part'
    end select
    if (map(pos(1),pos(2))/=TREE) return

    if (pos(2)+dist > size(map,2)) return

    do i=0, n
      right_top(1) = pos(1) + dist - i
      right_top(2) = pos(2)        + i

      left_bot(1)  = pos(1)        - i
      left_bot(2)  = pos(2) + dist - i

      right_bot(1) = pos(1) + dist - i-i
      right_bot(2) = pos(2) + dist + i-i

      if (any( [right_top, left_bot, right_bot] < 1) .or. &
          any( [right_top(1), left_bot(1), right_bot(1)] > size(map,1)) .or. &
          any( [right_top(2), left_bot(2), right_bot(2)] > size(map,2)) ) cycle
      if (map(right_top(1), right_top(2))==TREE .and. &
          map(right_bot(1), right_bot(2))==TREE .and. &
          map(left_bot(1), left_bot(2))==TREE) count_square = count_square + 1
    end do
  end function

end module