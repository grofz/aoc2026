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
    integer :: nrow, ncol, wire_segments
    logical :: wire_loops = .false.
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
    call do_forced_moves(board, is_valid)
    if (.not. is_valid) error stop 'something went wrong in Part 1'

   !print *, 'PART 1 RESULT - JOINS'
   !call monitor(board, 1)
   !print *, 'PART 1 RESULT - HAS WIRE'
   !call monitor(board, 2)
    print '(i0," unfilled for part 1")', count(board%map==EMPTY)

    ans1 = evaluate_map(board)
    print '("09 Part1: ",i0,l2)', ans1, ans1==8037864807_I8

    ! Part 2
    call dfs(board)
    call monitor(board, 1)
    ans2 = evaluate_map(board)
    print '("09 Part2: ",i0,l2)', ans2, ans2==8717485859_I8
  end subroutine day2609


  subroutine dfs(this)
    type(board_t), intent(inout) :: this

    type(board_t), allocatable :: stack(:)
    type(move_t), allocatable :: moves(:)
    type(board_t) :: current, wrk
    integer :: nstack, i
    logical :: is_valid

    allocate(stack(0))
    nstack = 0
    call push(stack, nstack, this)

    MAINLOOP: do while (nstack>0)
      call pop(stack, nstack, current)
      call do_forced_moves(current, is_valid)
      call initialize_wire_id(current)
      if (current%wire_segments==1) then
        if (count(current%map==EMPTY)==0) then
          this = current
          exit MAINLOOP
        end if
      end if
      if (current%wire_loops) then
        cycle MAINLOOP
      else if (.not. is_valid) then
        cycle MAINLOOP
      end if
      moves = generate_valid_moves(current)
      do i=1, size(moves)
        wrk = current
        wrk%map(moves(i)%pos(1), moves(i)%pos(2)) = moves(i)%tile
        call push(stack, nstack, wrk)
      end do
    end do MAINLOOP
  end subroutine


  subroutine push(this, n, item)
    type(board_t), intent(inout), allocatable :: this(:)
    integer, intent(inout) :: n
    type(board_t), intent(in) :: item
    if (size(this)==n) then
      block
        type(board_t), allocatable :: tmp(:)
        integer :: i
        allocate(tmp(max(1,2*size(this))))
        do i=1, n
          tmp(i) = this(i)
        end do
        !tmp(1:n) = this
        call move_alloc(tmp, this)
      end block
    end if
    n = n+1
    this(n) = item
  end subroutine


  subroutine pop(this, n, item)
    class(board_t), intent(inout) :: this(:)
    integer, intent(inout) :: n
    type(board_t), intent(out) :: item
    if (n==0) error stop 'empty stack'
    item = this(n)
    n = n-1
  end subroutine


  function generate_valid_moves(this) result (moves)
    type(board_t), intent(in) :: this
    type(move_t), allocatable :: moves(:)

    integer :: i, j, k, m, nmoves
    character(len=1) :: ngb_tile
    logical :: valid
    type(move_t), allocatable :: tmp(:)

    allocate(moves(0))
    nmoves = 0

    OUTLOOP: do i=1,this%nrow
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
      exit OUTLOOP ! we got all moves for one tile, this is all needed for DFS
    end do
    end do OUTLOOP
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
      stage1 = .false.
      stage2 = .false.
      call count_joins(this)
      if (count( &
          this%map(1:this%nrow,1:this%ncol)==EMPTY .and. &
            (count(this%joins, dim=1)<=1 .or. count(this%has_wire, dim=1)>2) &
          ) >0)  then
        is_valid = .false.
        return
      end if
      call fill_obvious_tiles(this, 1, counter)
      if (.not. is_valid) return
      stage1 = counter/=0 ! did at least one cycle

      call count_joins(this)
      call fill_obvious_tiles(this, 2, counter)
      if (.not. is_valid) return
      stage2 = counter/=0 ! did at least one cycle

      if (.not. (stage1 .or. stage2)) exit
    end do
  end subroutine


  subroutine fill_obvious_tiles(this, stage, counter)
    type(board_t), intent(inout), target :: this
    integer, intent(in) :: stage
    integer, intent(out) :: counter

    integer :: posr, posc
    logical, pointer :: joins(:)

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
      end associate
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


  subroutine count_joins(this)
    type(board_t), intent(inout) :: this

    integer :: idir, i, j, posr, posc

    this%joins = .false.
    this%has_wire = .false.

    do posr = 1, this%nrow
    do posc = 1, this%ncol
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

    this%wire_segments = 0
    this%wire_id = 0
    this%wire_loops = .false.
    do i=1, this%nrow
    do j=1, this%ncol
      if (this%map(i,j)==EMPTY .or. this%map(i,j)==OBSTRUCTION) cycle
      if (this%wire_id(i,j)/=0) cycle
      this%wire_segments = this%wire_segments + 1
      call walk_and_mark(this, i, j, this%wire_segments)
    end do
    end do
  end subroutine initialize_wire_id


  subroutine walk_and_mark(this, iroot, jroot, wire_id)
    type(board_t), intent(inout) :: this
    integer, intent(in) :: iroot, jroot, wire_id

    integer, allocatable :: pos_stack(:,:)
    integer :: idir, ingb, jngb, nstack, i, j, prev_i, prev_j

    allocate(pos_stack(4,0))
    nstack = 0
    call push_pos(iroot, jroot, -1, -1)

    STACKLOOP: do while(nstack>0)
      call pop_pos(i, j, prev_i, prev_j)
      if (this%wire_id(i,j) == wire_id) then
        this%wire_loops = .true.
        exit STACKLOOP
      end if
      this%wire_id(i,j) = wire_id
      do idir=1, 4
        ingb = i + DIRS(1, idir)
        jngb = j + DIRS(2, idir)
        if (ingb==prev_i .and. jngb==prev_j) cycle
        if (this%map(ingb, jngb)==EMPTY .or. this%map(ingb, jngb)==OBSTRUCTION) cycle
        if (can_joined_from(this%map(ingb,jngb), idir) .and. &
            can_joined_from(this%map(i,j), OPP_DIRS(idir))) &
          call push_pos(ingb, jngb, i, j)
      end do
    end do STACKLOOP
    deallocate(pos_stack)
  contains
    subroutine pop_pos(ii,jj,kk,mm)
      integer, intent(out) :: ii, jj, kk, mm
      ii = pos_stack(1,nstack)
      jj = pos_stack(2,nstack)
      kk = pos_stack(3,nstack)
      mm = pos_stack(4,nstack)
      nstack = nstack - 1
    end subroutine

    subroutine push_pos(ii,jj,kk,mm)
      integer, intent(in) :: ii, jj, kk, mm
      integer, allocatable :: tmp(:,:)
      if (size(pos_stack,2)==nstack) then
        allocate(tmp(4,max(1,2*size(pos_stack,2))))
        tmp(:,1:nstack) = pos_stack
        call move_alloc(tmp, pos_stack)
      end if
      nstack = nstack + 1
      pos_stack(:,nstack) = [ii, jj, kk, mm]
    end subroutine
  end subroutine walk_and_mark

end module day2609_mod