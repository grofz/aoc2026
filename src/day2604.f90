  module day2604_mod
    use parse_mod, only : string_t, read_strings
    implicit none

    character(len=*), parameter :: LIST_OF_COLOURS = 'roygbv'

  contains

    subroutine day2604(file)
      character(len=*), intent(in) :: file

      type(string_t), allocatable :: lines(:)
      integer :: i, ans1, ans2
      character(len=:), allocatable :: instruction, huge_barcode

      lines = read_strings(file)
      ans1 = 0
      huge_barcode = ''
      do i=1, size(lines)
        print *, lines(i)%str, validate_barcode(lines(i)%str, 'r')
        call find_instruction(lines(i)%str, instruction)
        print *, '... ',instruction
        ans1 = ans1 + len(instruction)
        huge_barcode = huge_barcode // lines(i)%str
      end do

      print '("04 Part 1: ",i0,l2)', ans1, ans1==7979

      huge_barcode = 'rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r'
      print *, huge_barcode
      call find_instruction(huge_barcode, instruction)
      ans2 = len(instruction)
      print '("04 Part 2: ",i0,l2)', ans2, ans2==7979


    end subroutine day2604


    subroutine find_instruction(barcode, instruction)
      character(len=*), intent(in) :: barcode
      character(len=:), allocatable :: instruction

      integer :: ninstr, i, j
      integer, allocatable :: flags(:)

      if (allocated(instruction)) deallocate(instruction)

      if (scan(barcode, LIST_OF_COLOURS) == 0) then
        instruction = 'r' ! any instruction is ok
        return
      end if

      MAINLOOP: do ninstr=1, len_trim(barcode)
        if (allocated(flags)) deallocate(flags)
print *, 'loop ',ninstr,' out of ',len_trim(barcode)

        allocate(flags(ninstr), source=get_next_flag(barcode,0))
        allocate(character(len=ninstr) :: instruction)
        do i=1, ninstr
          instruction(i:i) = LIST_OF_COLOURS(flags(i):flags(i))
        end do
        ! test all variations of the length "ninstr" until valid code found
        do
 print *,'testing ',instruction,' on ',barcode
 print *,' ... with result ',validate_barcode(barcode, instruction)
          if (validate_barcode(barcode, instruction) == 0 ) exit MAINLOOP
          NEXTLOOP: do i=1, ninstr
            j = get_next_flag(barcode, flags(i))
            if (j /= 0) then
              flags(i) = flags(i) + 1
              exit NEXTLOOP
            else
              flags(i) = get_next_flag(barcode, 0)
            end if
          end do NEXTLOOP
          if (i==ninstr+1) then
            deallocate(instruction)
            cycle MAINLOOP
          end if

          do i=1, ninstr
            instruction(i:i) = LIST_OF_COLOURS(flags(i):flags(i))
          end do
        end do
      end do MAINLOOP

      if (.not. allocated(instruction)) error stop 'instruction not found'


    end subroutine find_instruction


    pure integer function get_next_flag(barcode, flag)
      character(len=*), intent(in) :: barcode
      integer, intent(in) :: flag

      integer :: i

      do i=flag+1, len(LIST_OF_COLOURS)
        if (scan(barcode, LIST_OF_COLOURS(i:i)) /= 0) exit
      end do
      if (i == len(LIST_OF_COLOURS)+1) then
        get_next_flag = 0
      else
        get_next_flag = i
      end if
    end function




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
