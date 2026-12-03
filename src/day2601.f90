  module day2601_mod
    use iso_fortran_env, only : i8 =>int64
    use parse_mod, only : string_t, read_strings
    use pqueue_mod, only : pqueue_t
    implicit none
  contains

    subroutine day2601(file)
      character(len=*), intent(in) :: file

      type(string_t), allocatable :: lines(:)
      integer, allocatable :: counts(:)
      integer, parameter :: hash_size = 999, max_queue_size = 3
      integer :: i, current_id, top_item(2)
      integer(i8) :: ans1, ans2
      type(pqueue_t) :: pq, pq2

      ! count each id
      lines = read_strings(file)
      allocate(counts(hash_size), source=0)
      do i=1, size(lines)
        read(lines(i)%str,*) current_id
        if (current_id < 1 .or. current_id > hash_size) &
            error stop 'current_id not valid'
        counts(current_id) = counts(current_id) + 1
      end do

      ! build min and max heaps of the most and least common items
      call pq%initialize(nrows=hash_size, ncols=1)
      call pq2%initialize(nrows=hash_size, ncols=1)

      do i=1, hash_size
        if (counts(i)==0) cycle

        ! least common items for Part 2
        if (pq2%size() < max_queue_size) then
          call pq2%insert(item=[i,1], priority=-counts(i))
        else
          top_item = pq2%peek_top()
          if (counts(i) < counts(top_item(1))) then
            call pq2%top(top_item)
            call pq2%insert(item=[i,1], priority=-counts(i))
          end if
        end if

        ! most common items for Part 1
        if (pq%size() < max_queue_size) then
          call pq%insert(item=[i,1], priority=counts(i))
        else
          top_item = pq%peek_top()
          if (counts(i) > counts(top_item(1))) then
            call pq%top(top_item)
            call pq%insert(item=[i,1], priority=counts(i))
          end if
        end if
      end do

      ans1 = 1
      do while (pq%size() > 0)
        call pq%top(top_item)
        ans1 = ans1 * top_item(1)
      end do

      ans2 = 1
      do while (pq2%size() > 0)
        call pq2%top(top_item)
        ans2 = ans2 * top_item(1)
      end do

      print '("01: Part 1 ",i0,l2)', ans1, ans1==558775350_i8
      print '("01: Part 2 ",i0,l2)', ans2, ans2==85599756_i8

    end subroutine day2601
  end module day2601_mod
