module day2607_mod
  use parse_mod, only : string_t, read_strings, split
  implicit none

  integer, parameter :: TYPE_XY=0, TYPE_REL_TO_POINT=1, TYPE_MIDDLE=2, TYPE_USELESS=-1

  type node_t
    logical :: xy_known = .false.
    integer :: xy(2), delta_xy(2)
    integer :: ids(2) = 0
    integer :: type=-2
    integer :: myid
    type(string_t) :: name
  end type node_t

contains
  subroutine day2607(file)
    character(len=*), intent(in) :: file

    type(string_t), allocatable :: lines(:), names(:)
    type(node_t), allocatable :: nodes(:)
    character(len=11) :: ans1
    integer :: shovel_id, fid, i, bigx_id

    lines = read_strings(file)
    names = read_names(lines)
    nodes = read_nodes(lines, names)
print *, 'nodes read ', size(nodes)
    shovel_id = name2id('SHOVEL', names)
!   bigx_id = name2id('X', names)
    bigx_id = 0
print *, 'shovel and X are   ', shovel_id, bigx_id
    call obtain_positions(shovel_id, nodes)
print *, 'shovel is at  ', nodes(shovel_id)%xy, nodes(shovel_id)%xy_known
    if (nodes(shovel_id)%xy_known) then
      write(ans1,'(i0,",",i0)') nodes(shovel_id)%xy
    else
      ans1 = 'error'
    end if

    ! Part 2
    print *, count(nodes%xy_known), count(.not. nodes%xy_known), count(nodes%type==TYPE_USELESS)
    do i=1,size(nodes)
      if (nodes(i)%type /= TYPE_USELESS) &
        call obtain_positions(i, nodes)
    end do
    print *, count(nodes%xy_known), count(.not. nodes%xy_known), count(nodes%type==TYPE_USELESS)

    open(newunit=fid,file='day7.dat',status='replace')
    do i=1, size(nodes)
      if (nodes(i)%xy_known) write(fid,*) nodes(i)%xy, nodes(i)%name%str
    end do
    close(fid)

    print '("07 Part 1: ",a,l2)',ans1, ans1=='11165,19104'
  end subroutine day2607


  recursive subroutine obtain_positions(myid, nodes)
    integer, intent(in) :: myid
    type(node_t), intent(inout) :: nodes(:)

    integer :: next_id(2)

!print *, 'in node ',nodes(myid)%name%str, nodes(myid)%xy_known, nodes(myid)%type
    if (nodes(myid)%type == TYPE_USELESS) return
    if (nodes(myid)%xy_known) return

    select case (nodes(myid)%type)
    case(TYPE_MIDDLE)
      next_id(1:2) = nodes(myid)%ids(1:2)
      call obtain_positions(next_id(1), nodes)
      call obtain_positions(next_id(2), nodes)
      if (nodes(next_id(1))%xy_known .and. nodes(next_id(2))%xy_known) then
        associate(xy1=>nodes(next_id(1))%xy, xy2=>nodes(next_id(2))%xy)
          nodes(myid)%xy = (xy1 + xy2) / 2
        end associate
        nodes(myid)%xy_known = .true.
      else
        ! unsuccesfull search
      end if

    case(TYPE_REL_TO_POINT)
      next_id(1) = nodes(myid)%ids(1)
      call obtain_positions(next_id(1), nodes)
      if (nodes(next_id(1))%xy_known) then
        associate(xy=>nodes(next_id(1))%xy)
          nodes(myid)%xy = xy + nodes(myid)%delta_xy
          nodes(myid)%xy_known = .true.
        end associate
      else
        ! unsuccesfull
      end if

    case(TYPE_USELESS)
      error stop 'we need an useless node'

    case default
      error stop 'unexpected type'
    end select
  end subroutine


  ! ===============
  ! PARSING SECTION
  ! ===============
  function read_nodes(lines, names) result(nodes)
    type(string_t), intent(in) :: lines(:), names(:)
    type(node_t), allocatable :: nodes(:)

    integer :: i, ios
    type(string_t), allocatable :: tokens(:)

    allocate(nodes(size(lines)))
    do i=1, size(lines)
      associate(new => nodes(i))
        call split(lines(i)%str, ' ', tokens)
        if (size(tokens)<4) error stop 'invalid syntax - too short'
        if (tokens(2)%str /= 'is') error stop 'invalid syntax - is expected'

        new%myid = name2id(tokens(1)%str, names)
        new%name = tokens(1)
        new%xy_known = .false.

        select case(tokens(3)%str)
        case('at')      ! example: A is at 10606,13707
          new%type=TYPE_XY
          read(tokens(4)%str,*,iostat=ios) new%xy
          if (ios /= 0) error stop 'could not read position'
          new%xy_known = .true.

        case('between') ! example: SHOVEL is between F and C
          if (size(tokens)<6) error stop 'invalid syntax - 6 words expected'
          if (tokens(5)%str/='and') error stop 'invalid syntax - and expected'
          new%ids = 0
          if (name_exists(tokens(4)%str, names)) new%ids(1) = name2id(tokens(4)%str, names)
          if (name_exists(tokens(6)%str, names)) new%ids(2) = name2id(tokens(6)%str, names)
          if (any(new%ids(1:2)<1)) then
            new%type=TYPE_USELESS
          else
            new%type=TYPE_MIDDLE
          end if

        case default    ! example: C is -91,+60 from D
          if (size(tokens)<5) error stop 'invalid syntax - 5 words expected'
          if (tokens(4)%str/='from') error stop 'invalid syntax - from expected'
          new%type=TYPE_REL_TO_POINT
          read(tokens(3)%str,*,iostat=ios) new%delta_xy
          if (ios /= 0) error stop 'could not read relative position'
          if (name_exists(tokens(5)%str, names)) then
            new%ids(1) = name2id(tokens(5)%str, names)
          else
            new%type = TYPE_USELESS
          end if
        end select
      end associate
    end do
  end function read_nodes


  function read_names(lines) result(names)
    type(string_t), intent(in) :: lines(:)
    type(string_t), allocatable :: names(:)
!
! read and parse names from the file
!
    integer :: i
    type(string_t), allocatable :: tokens(:)

    allocate(names(size(lines)))
    do i=1, size(lines)
      call split(lines(i)%str, ' ', tokens)
      names(i) = tokens(1)
    end do
  end function read_names


  pure logical function name_exists(name, names) result(exists)
    character(len=*), intent(in) :: name
    type(string_t), intent(in) :: names(:)

    integer :: i
    exists = .false.
    do i=1, size(names)
      if (name /= names(i)%str) cycle
      exists = .true.
      exit
    end do
  end function name_exists


  pure integer function name2id(name, names) result(id)
    character(len=*), intent(in) :: name
    type(string_t), intent(in) :: names(:)

    integer :: i
    do i=1, size(names)
      if (name == names(i)%str) exit
    end do
    if (i <= size(names)) then
      id = i
      return
    end if
    error stop 'name2id - name not in the list'
  end function name2id

end module day2607_mod