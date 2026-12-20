module day2609_mod
  use parse_mod, only : read_pattern
  use iso_fortran_env, only : output_unit, I8=>int64
  implicit none

  character(len=*), parameter :: WIRE_CATALOG='|-F7LJ', OBSTRUCTION='#', EMPTY='.'
  integer, parameter :: WIRE_COST(*)=[2, 3, 5, 7, 11, 13]
  integer, parameter :: NORTH=1, EAST=2, SOUTH=3, WEST=4
  integer, parameter :: OPP_DIRS(*) = [SOUTH, WEST, NORTH, EAST]
  integer, parameter :: DIRS(2,4) = reshape([-1, 0, 0, 1, 1, 0, 0, -1],[2,4])

  type board_t
    character(len=1), allocatable :: map(:,:)
    logical, allocatable :: joins(:,:,:)
    logical, allocatable :: has_wire(:,:,:)
    integer, allocatable :: wire_id(:,:)
    integer :: nrow, ncol, wire_segments, max_wire_id
  end type

  type move_t
    character(len=1) :: tile
    integer :: pos(2)
  end type

contains
  subroutine day2609(file)
    character(len=*), intent(in) :: file

    type(board_t) :: board
    type(move_t), allocatable :: moves(:)

    integer(I8) :: ans1, ans2
    logical :: is_valid

print *, 'PART 1 FILE ',file
    call board_read_map(board, file)
    call initialize_wire_id(board)
    call do_forced_moves(board, is_valid)
    if (.not. is_valid) error stop 'something went wrong in Part 1'

    print *, 'PART 1 RESULT - JOINS'
    call monitor(board, 1)
    print *, 'PART 1 RESULT - HAS WIRE'
    call monitor(board, 2)
    print '(i0," unfilled for part 1")', count(board%map==EMPTY)

    ans1 = evaluate_map(board)
    print '("09 Part1: ",i0,l2)', ans1, ans1==8037864807_I8

    ! Part 2
    print *, 'wire_segments ', board%wire_segments, board%max_wire_id
    moves = generate_valid_moves(board)
    block
      integer :: i, j
      do i=1,board%nrow
        print '(*(i3,1x))', (board%wire_id(i,j), j=1,board%ncol)
      end do
      do i=1, size(moves)
        print *, moves(i)
      end do
    end block
  end subroutine day2609


  function generate_valid_moves(this) result (moves)
    type(board_t), intent(in) :: this
    type(move_t), allocatable :: moves(:)

    integer :: i, j, k, m, nmoves
    character(len=1) :: ngb_tile
    logical :: valid
    type(move_t), allocatable :: tmp(:)

    allocate(moves(0))
    nmoves = 0

    do i=1,this%nrow
    do j=1,this%ncol
      if (this%map(i,j)/=EMPTY) cycle
      if (count(this%has_wire(:,i,j))/=1) cycle
      LOOP: do m=1, len(WIRE_CATALOG)
        do k=1,4
          ! we reqiure our new tile must be joinable from wire's direction
          if (this%has_wire(k,i,j)) then
            if (.not. can_joined_from(WIRE_CATALOG(m:m),OPP_DIRS(k))) cycle LOOP
          end if
        end do
        select case (WIRE_CATALOG(m:m))
        case('-')
          valid = can_joined_from(this%map(i+DIRS(1,WEST),j+DIRS(2,WEST)),WEST) .and. &
                  can_joined_from(this%map(i+DIRS(1,EAST),j+DIRS(2,EAST)),EAST)
        case('|')
          valid = can_joined_from(this%map(i+DIRS(1,NORTH),j+DIRS(2,NORTH)),NORTH) .and. &
                  can_joined_from(this%map(i+DIRS(1,SOUTH),j+DIRS(2,SOUTH)),SOUTH)
        case('7')
          valid = can_joined_from(this%map(i+DIRS(1,WEST),j+DIRS(2,WEST)),WEST) .and. &
                  can_joined_from(this%map(i+DIRS(1,SOUTH),j+DIRS(2,SOUTH)),SOUTH)
        case('J')
          valid = can_joined_from(this%map(i+DIRS(1,WEST),j+DIRS(2,WEST)),WEST) .and. &
                  can_joined_from(this%map(i+DIRS(1,NORTH),j+DIRS(2,NORTH)),NORTH)
        case('L')
          valid = can_joined_from(this%map(i+DIRS(1,EAST),j+DIRS(2,EAST)),EAST) .and. &
                  can_joined_from(this%map(i+DIRS(1,NORTH),j+DIRS(2,NORTH)),NORTH)
        case('F')
          valid = can_joined_from(this%map(i+DIRS(1,EAST),j+DIRS(2,EAST)),EAST) .and. &
                  can_joined_from(this%map(i+DIRS(1,SOUTH),j+DIRS(2,SOUTH)),SOUTH)
        case default
          error stop 'invalid branch'
        end select
        if (.not. valid) cycle LOOP

        ! add the move to the array
        if (size(moves) <= nmoves) then
          allocate(tmp(max(1,2*size(moves))))
          tmp(1:nmoves) = moves
          call move_alloc(tmp, moves)
        end if
        nmoves = nmoves + 1
        moves(nmoves)%pos = [i, j]
        moves(nmoves)%tile = WIRE_CATALOG(m:m)
      end do LOOP
    end do
    end do
    allocate(tmp(nmoves))
    tmp = moves(1:nmoves)
    call move_alloc(tmp,moves)
  end function generate_valid_moves


  subroutine do_forced_moves(this, is_valid)
    class(board_t), intent(inout) :: this
    logical, intent(out) :: is_valid

    logical :: stage1, stage2
    integer :: i,j, counter

    is_valid = .true. ! TODO for now
    do
      print '("   Unfilled ",i0," tiles")', count(this%map==EMPTY)
      stage1 = .false.
      stage2 = .false.
      call count_joins(this)
      if (count( &
          this%map(1:this%nrow,1:this%ncol)==EMPTY .and. &
            (count(this%joins, dim=1)<=1 .or. count(this%has_wire, dim=1)>2) &
          ) >0)  then
        is_valid = .false.
print *, 'is valid is false'
        return
      end if
      print '(4x,i0," identified in stage 1")', count(count(this%joins, dim=1)==2)
      call fill_obvious_tiles(this, 1, counter, is_valid)
      if (.not. is_valid) return
      stage1 = counter/=0 ! did at least one cycle

      call count_joins(this)
      print '(4x,i0," identified in stage 2")', count(count(this%has_wire,dim=1)==2)
      call fill_obvious_tiles(this, 2, counter, is_valid)
      if (.not. is_valid) return
      stage2 = counter/=0 ! did at least one cycle

      if (.not. (stage1 .or. stage2)) exit
    end do
  end subroutine


  subroutine fill_obvious_tiles(this, stage, counter, is_valid)
    type(board_t), intent(inout), target :: this
    integer, intent(in) :: stage
    integer, intent(out) :: counter
    logical, intent(out) :: is_valid

    integer :: posr, posc
    logical, pointer :: joins(:)

    is_valid = .true.
    counter = 0
    do posr=1, this%nrow
    do posc=1, this%ncol
      if (this%map(posr,posc)/=EMPTY) cycle
      if (stage==1) then
        joins => this%joins(:, posr, posc)
      else if (stage==2) then
        joins => this%has_wire(:, posr, posc)
      end if
      if (count(joins) /= 2) cycle
      associate( tile => this%map(posr,posc))
        if (joins(EAST) .and. joins(WEST)) then
          tile = '-'
        else if (joins(NORTH) .and. joins(SOUTH)) then
          tile = '|'
        else if (joins(NORTH) .and. joins(WEST)) then
          tile = 'J'
        else if (joins(NORTH) .and. joins(EAST)) then
          tile = 'L'
        else if (joins(SOUTH) .and. joins(EAST)) then
          tile = 'F'
        else if (joins(SOUTH) .and. joins(WEST)) then
          tile = '7'
        else
          error stop 'unexpected branch'
        end if
        call set_wire_id(this,  posr,  posc, is_valid)
      end associate
      if (.not. is_valid) return
      counter = counter + 1
    end do
    end do
  end subroutine fill_obvious_tiles


  subroutine monitor(this, stage)
    class(board_t), intent(in) :: this
    integer, intent(in) :: stage

    integer :: i, j
    character(len=1) :: buf, buf2

    buf = ' '
    buf2 = ' '

    do i=1,this%nrow
      do j=1,this%ncol
        buf2 = ' '
        if (this%map(i,j)/=EMPTY) then
          write(buf,'(a)') this%map(i,j)
        else if (stage==1) then
          write(buf,'(i1)') count(this%joins(:,i,j))
        else if (stage==2) then
          write(buf,'(i1)') count(this%has_wire(:,i,j))
        else
          error stop 'unexpected branch'
        end if
        write(output_unit,'(a,a)',advance='no') buf, buf2
      end do
      write(output_unit,*)
    end do
    print *
  end subroutine


  subroutine count_joins(this, inow, jnow)
    type(board_t), intent(inout) :: this
    integer, intent(in), optional :: inow, jnow

    integer :: idir, i, j, posr, posc
    integer :: rfrom, rto, cfrom, cto

    if (present(inow) .and. present(jnow)) then
      rfrom = max(1, inow-1)
      rto = min(this%nrow, inow+1)
      cfrom = max(1, jnow-1)
      cto = min(this%ncol, jnow+1)
    else
      rfrom = 1
      rto = this%nrow
      cfrom = 1
      cto = this%ncol
      this%joins = .false.
      this%has_wire = .false.
    end if

    do posr=1, this%nrow
    do posc=1, this%ncol
      if (this%map(posr,posc)/=EMPTY) cycle
      do idir=1, size(DIRS,2) 
        i = posr + DIRS(1,idir)
        j = posc + DIRS(2,idir)
        this%joins(idir, posr, posc) = can_joined_from(this%map(i,j), idir)
       !if (can_joined_from(this%map(i,j), idir)) &
       !  this%joins(idir, posr, posc) = .true.
        this%has_wire(idir,posr,posc) = &
            (this%joins(idir, posr, posc) .and. this%map(i,j)/=EMPTY)
       !if (this%joins(idir, posr, posc) .and. this%map(i,j)/=EMPTY) &
       !  this%has_wire(idir,posr,posc) = .true.
      end do
    end do
    end do
  end subroutine count_joins


  function can_joined_from(tile, dirin) result(can)
    character(len=1), intent(in) :: tile
    integer, intent(in) :: dirin
    logical :: can

    select case(tile)
    case(OBSTRUCTION)
      can = .false.
    case(EMPTY)
      can = .true. ! '.' tile can be connected from any direction
    case('-')
      can = dirin==WEST .or. dirin==EAST
    case('|')
      can = dirin==NORTH .or. dirin==SOUTH
    case('F')
      can = dirin==NORTH .or. dirin==WEST
    case('7')
      can = dirin==NORTH .or. dirin==EAST
    case('L')
      can = dirin==SOUTH .or. dirin==WEST
    case('J')
      can = dirin==SOUTH .or. dirin==EAST
    case default
      error stop 'invalid tile'
    end select
  end function can_joined_from


  subroutine board_read_map(this, file)
    class(board_t), intent(inout) :: this
    character(len=*), intent(in) :: file

    character(len=1), allocatable :: map(:,:)

    map = read_pattern(file)
    this%nrow = size(map,1)
    this%ncol = size(map,2)
    allocate(this%map(0:this%nrow+1, 0:this%ncol+1))
    this%map(1:size(map,1),1:size(map,2)) = map
    this%map(0,:) = OBSTRUCTION
    this%map(this%nrow+1,:) = OBSTRUCTION
    this%map(1:this%nrow,0) = OBSTRUCTION
    this%map(1:this%nrow,this%ncol+1) = OBSTRUCTION
    allocate(this%joins(4, this%nrow,this%ncol), source=.false.)
    allocate(this%has_wire(4, this%nrow, this%ncol), source = .false.)
    allocate(this%wire_id(this%nrow, this%ncol), source=0)
  end subroutine board_read_map


  function evaluate_map(this) result(val)
    class(board_t), intent(in) :: this
    integer(I8) :: val

    integer :: irow, jcol, base_val, pos_factor 

    val = 0
    do irow = 1, this%nrow
      do jcol = 1, this%ncol
        associate(tile=>this%map(irow,jcol))
          if (tile==OBSTRUCTION .or. TILE==EMPTY) cycle
          base_val = scan(WIRE_CATALOG, tile)
          if (base_val==0) error stop 'wire not in the catalog'
          base_val = WIRE_COST(base_val)
          pos_factor = 1 + (irow-1) + (jcol-1)*1000
          val = val + int(base_val*pos_factor, I8)
        end associate
      end do
    end do
  end function evaluate_map


  subroutine initialize_wire_id(this)
    class(board_t), intent(inout) :: this

    integer :: i, j

    this%max_wire_id = 0
    this%wire_segments = 0
    this%wire_id = 0
    do i=1, this%nrow
    do j=1, this%ncol
      if (this%map(i,j)==EMPTY .or. this%map(i,j)==OBSTRUCTION) cycle
      if (this%wire_id(i,j)/=0) cycle
      this%wire_segments = this%wire_segments + 1
      this%max_wire_id = this%max_wire_id + 1
      call walk_and_mark(this, i, j, this%max_wire_id)
    end do
    end do
  end subroutine initialize_wire_id


  subroutine set_wire_id(this, i, j, no_selfloop)
    type(board_t), intent(inout) :: this
    integer, intent(in) :: i, j
    logical, intent(out) :: no_selfloop
!
! A wire has been placed at postion [i,j]. Look around and assign the
! wire its id
!
    integer :: k
    no_selfloop = .true.

    select case (count(this%has_wire(:,i,j)))
    case(0) ! no wires around
      this%max_wire_id = this%max_wire_id + 1
      this%wire_segments = this%wire_segments + 1
      this%wire_id(i,j) = this%max_wire_id
    case(1) ! just one wire, inherit its id
      do k=1,4
        if (.not. this%has_wire(k,i,j)) cycle 
        this%wire_id(i,j) = this%wire_id(i+DIRS(1,k), j+DIRS(2,k))
        exit
      end do
      if (k==5) error stop 'inconsitency'
    case(2) ! joining two wires
      block
        integer :: ids(2)
        ids = 0
        do k=1,4
          if (.not. this%has_wire(k,i,j)) cycle
          if (ids(1)==0) then
            ids(1) = this%wire_id(i+DIRS(1,k), j+DIRS(2,k))
          else if (ids(2)==0) then
            ids(2) = this%wire_id(i+DIRS(1,k), j+DIRS(2,k))
          else
            error stop 'inconsistency'
          end if
        end do
        if (any(ids==0)) then
          error stop 'both ids are zero - inconsistency'
        else if (ids(1)==ids(2)) then
          no_selfloop = .false.
print *, 'self-loop detected '
          return
        else
          call walk_and_mark(this, i, j, minval(ids))
          this%wire_segments = this%wire_segments - 1
        end if
      end block
    case default
      error stop 'more than two has_wire'
    end select
    call count_joins(this, i, j) ! update joins and has_wire
  end subroutine set_wire_id


  recursive subroutine walk_and_mark(this, i, j, wire_id)
    type(board_t), intent(inout) :: this
    integer, intent(in) :: i, j, wire_id

    integer :: idir, ingb, jngb

    this%wire_id(i,j) = wire_id
    do idir=1, 4
      ingb = i + DIRS(1, idir)
      jngb = j + DIRS(2, idir)
      if (this%map(ingb, jngb)==EMPTY .or. this%map(ingb, jngb)==OBSTRUCTION) cycle
      if (this%wire_id(ingb, jngb)==wire_id) cycle
      if (can_joined_from(this%map(ingb,jngb), idir) .and. &
          can_joined_from(this%map(i,j), OPP_DIRS(idir))) &
        call walk_and_mark(this, ingb, jngb, wire_id)
    end do
  end subroutine

end module day2609_mod