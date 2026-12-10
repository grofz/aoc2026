  module day2604_mod
    use parse_mod, only : string_t, read_strings
    implicit none
    private
    public day2604

    character(len=*), parameter :: LIST_OF_COLOURS = 'roygbv'

  contains

    subroutine day2604(file)
      character(len=*), intent(in) :: file

      type(string_t), allocatable :: lines(:)
      integer :: i, ans1, ans2
      character(len=:), allocatable :: instruction, huge_barcode

      lines = read_strings(file)
      ans1 = 0
      do i=1, size(lines)
        call find_instruction(lines(i)%str, instruction)
        ans1 = ans1 + len(instruction)
      end do
      print '("04 Part 1: ",i0,l2)', ans1, ans1==7979

      ! Part 2
      block ! join all lines
        integer :: n, j
        n = 0
        do i=1, size(lines)
          n = n + len_trim(lines(i)%str)
        end do
        allocate(character(len=n) :: huge_barcode)
        j = 0
        do i=1, size(lines)
          huge_barcode(j+1:j+len_trim(lines(i)%str)) = trim(lines(i)%str)
          j = j+len_trim(lines(i)%str)
        end do
      end block
      call find_instruction(huge_barcode, instruction)
      ans2 = len(instruction)
      print '("04 Part 2: ",i0,l2)', ans2, ans2==1724
    end subroutine day2604


    subroutine find_instruction(barcode, instruction)
      character(len=*), intent(in) :: barcode
      character(len=:), intent(out), allocatable :: instruction

      integer :: nlen, i, j
      logical :: colour_set, is_valid

      do nlen=1, len_trim(barcode)
        ! try construct instruction of the length "nlen"
        if (allocated(instruction)) deallocate(instruction)
        allocate(character(len=nlen) :: instruction)
        do i=1, nlen ! set and verify the i-th character of the instruction
          colour_set = .false.
          is_valid = .true.
          j = i
          do
            if (barcode(j:j)/='?') then ! all ? may be ignored
              if (.not. colour_set) then
                instruction(i:i) = barcode(j:j)
                colour_set = .true.
              else if (instruction(i:i) /= barcode(j:j)) then
                is_valid = .false.
                exit
              end if
            end if
            j = j + nlen
            if (j > len_trim(barcode)) exit
          end do
          ! set anything if only "?" encountered
          if (.not. colour_set) instruction(i:i) = 'r'
          if (.not. is_valid) exit
        end do
        ! instruction seems valid, no more searching
        if (is_valid) exit
      end do
      if (.not. is_valid) error stop 'instruction not found'
      if (validate_barcode(barcode, instruction)/= 0) &
        error stop 'algorithm did not produce valid instruction'
    end subroutine find_instruction


    pure function validate_barcode(barcode, instruction) result(fail_pos)
      character(len=*), intent(in) :: barcode, instruction
      integer :: fail_pos
!
! Return 0 if instruction matches barcode, or the first position where it
! fails otherwise
!
      integer :: i, j, n

      n = len_trim(instruction)
      do i = 1, len_trim(barcode)
        j = mod(i-1,n) + 1
        if (barcode(i:i) /= '?' .and. barcode(i:i) /= instruction(j:j)) &
          exit
      end do
      if (i == len_trim(barcode)+1) then
        fail_pos = 0
      else
        fail_pos = i
      end if
    end function validate_barcode

  end module day2604_mod
