module day2605_mod
  use iso_fortran_env,  only : I8 => int64
  use parse_mod, only : string_t, read_strings
  implicit none

  integer, parameter :: TYPE_APPEND = 1, TYPE_MULT = 2, TYPE_DIV = 3, &
    TYPE_REPLACE = 4, TYPE_OCT = 5, TYPE_DELETE = 6

  type button_t
    integer :: type = 0
    integer :: a=-1, b=-1 ! parameters
  end type

contains

  subroutine day2605(file)
    character(len=*), intent(in) :: file

    type(button_t), allocatable :: buttons(:)
    integer :: i, j, k, ans1
    integer :: display
    logical :: arr(0:9999)
    integer(I8) :: ans2

    call import_buttons(file, buttons)

    ! Part 1
    arr = .false.
    do i=0, size(buttons)
    do j=0, size(buttons)
    do k=0, size(buttons)
      display = 0
      if (i/=0) display = press_button(display, buttons(i))
      if (j/=0) display = press_button(display, buttons(j))
      if (k/=0) display = press_button(display, buttons(k))
      if (display > ubound(arr,1)) error stop 'display value too big'
      arr(display) = .true.
    end do
    end do
    end do

    ans1 = 0
    do i=lbound(arr,1), ubound(arr,1)
      if (arr(i)) ans1 = ans1 + i
    end do

    ! Part 2
    arr = .false.
    display = 0
    call play_with_buttons(display, buttons, arr)

    ans2 = 0
    do i=lbound(arr,1), ubound(arr,1)
      if (arr(i)) ans2 = ans2 + int(i,I8)
    end do

    print '("05 Part 1: ",i0,l2)', ans1, ans1==25282
    print '("05 Part 2: ",i0,l2)', ans2, ans2==43083850 
  end subroutine day2605


  recursive subroutine play_with_buttons(display, buttons, arr)
    integer, intent(in) :: display
    type(button_t), intent(in) :: buttons(:) 
    logical, intent(inout) :: arr(0:)

    integer :: i, newdisplay

    if (arr(display)) return ! we got this number already (avoid infinite loops)
    arr(display) = .true.    ! record visited node

    do i=1, size(buttons)
      newdisplay = press_button(display, buttons(i))
      if (newdisplay > 9999) cycle
      call play_with_buttons(newdisplay, buttons, arr)
    end do
  end subroutine play_with_buttons


  pure integer function press_button(display, button) result(res)
    integer, intent(in) :: display
    type(button_t), intent(in) :: button

    select case(button%type)
    case(TYPE_APPEND)
      res = display*10 + button%a
    case(TYPE_MULT)
      res = display*button%a
    case(TYPE_DIV)
      res = display/button%a
    case(TYPE_REPLACE)
      res = replace(display, button%a, button%b)
    case(TYPE_OCT)
      res = dec2oct(display)
    case(TYPE_DELETE)
      res = display/10
    case default
      error stop 'unknonw button function'
    end select
  end function press_button


  pure integer function replace(old, a, b) result(new)
    integer, intent(in) :: old, a, b

    character(len=20) :: buf
    character(len=1)  :: bufa, bufb
    integer :: i, ios

    write(buf,'(i0)') old
    write(bufa,'(i1)') a
    write(bufb,'(i1)') b
    do i=1, len_trim(buf)
      if (buf(i:i)==bufa) buf(i:i)=bufb
    end do
    read(buf,*,iostat=ios) new
    if (ios/=0) error stop 'replace - replaced string not number'
  end function replace


  integer pure function dec2oct(dec) result(oct)
    integer, intent(in) :: dec

    integer :: a, rem, position

    a = dec
    oct = 0
    position = 0
    do
      rem = mod(a, 8) 
      oct = oct + 10**position * rem
      a = (a-rem)/8
      position = position + 1
      if (a==0) exit
    end do
  end function dec2oct


  subroutine import_buttons(file, buttons)
    character(len=*), intent(in) :: file
    type(button_t), allocatable, intent(out) :: buttons(:)

    type(string_t), allocatable :: lines(:)
    integer :: buffer_pos, ib, ie
    type(button_t) :: button

    lines = read_strings(file)
    buffer_pos = 1
    allocate(buttons(0))
    CONSUME_LOOP: do
      ib = scan(lines(1)%str(buffer_pos:),'[')
      ie = scan(lines(1)%str(buffer_pos:),']')
      if (ib==0 .and. ie==0) exit CONSUME_LOOP
      if (ib==0 .or. ie==0 .or. ib > ie) error stop 'pair of [] not found'
      ib = buffer_pos + ib - 1
      ie = buffer_pos + ie - 1
      button = parse_button(lines(1)%str(ib+1:ie-1))
      buttons = [buttons, button]
      buffer_pos = ie+1
    end do CONSUME_LOOP
  end subroutine


  pure type(button_t) function parse_button(str) result(new)
    character(len=*), intent(in) :: str

    select case(str)
    case('bksp')
      new%type = TYPE_DELETE
    case('oct')
      new%type = TYPE_OCT
    case default
      if (len(str)<1) error stop 'empty button'
      select case(str(1:1))
      case('/')
        new%type = TYPE_DIV
        new%a = parse_number(str(2:))
      case('*')
        new%type = TYPE_MULT
        new%a = parse_number(str(2:))
      case default
        if (scan(str,'-') /= 0) then
          if (scan(str,'-')+1/=scan(str,'>')) error stop 'invalid format'
          new%type = TYPE_REPLACE
          new%a = parse_number(str(1:scan(str,'-')-1))
          new%b = parse_number(str(scan(str,'>')+1:))
        else
          new%type = TYPE_APPEND
          new%a = parse_number(str)
        end if
      end select
    end select
  end function parse_button

  pure integer function parse_number(str) result(num)
    character(len=*), intent(in) :: str
    integer :: ios
    read(str, *, iostat=ios) num
    if (ios /= 0) error stop 'could not parse number '//str
  end function parse_number
end module day2605_mod