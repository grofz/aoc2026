module day2610_mod
  use iso_fortran_env, only : i8=>int64
  use parse_mod, only : read_strings, string_t
  implicit none

  integer, parameter :: dirs(2,4) = reshape( &
      [1, 0, 0, -1, -1, 0, 0, 1], [2,4]) ! down, left, up, right
  integer, parameter :: NO_ACCESS=-1

  type board_t
    character(len=1), allocatable :: map(:,:)
    integer, allocatable :: next(:,:), flat_dist(:), flat_pos_r(:)
    integer, allocatable :: pos_s(:,:)
    integer, allocatable :: pos_r(:,:)
    integer, allocatable :: dist(:,:)
  end type board_t

  type trie_t
    integer, allocatable :: arr(:,:)
    integer :: ncol = 0
  contains
    procedure :: init => trie_init
    procedure :: insert => trie_insert
  end type trie_t

  integer, parameter :: NULL = 0, LEAF_END = -1

  type state_t
    integer, allocatable :: flatpos_r(:)
    integer :: cost_so_far
  contains
    procedure, private, pass(old) :: state_assign_state
    generic :: assignment(=) => state_assign_state
    procedure :: optimistic_cost_estimate
    procedure :: is_target
    procedure :: next_state
  end type state_t

  type stack_of_states_t
    type(state_t), allocatable :: stack(:)
    integer :: nitems = 0
  contains
    procedure :: push => stack_of_states_push
    procedure :: pop => stack_of_states_pop
    procedure :: empty => stack_of_states_empty
  end type

contains

  subroutine day2610(file)
    character(len=*), intent(in) :: file

    type(board_t), allocatable :: boards(:)
    integer :: i, sol
    integer(I8) :: ans1, ans2

    call parse_input(file, boards)
    do i=1, size(boards)
      call calculate_distances(boards(i))
      call build_addresses(boards(i))
    end do
    ans1 = part_one(boards)
    print '("10 Part 1: ",i0,l2)', ans1, ans1==31585075200_i8

    ans2 = 1.0_i8
    do i=1, size(boards)
      call astar(boards(i), sol)
      if (sol==huge(sol)) error stop 'part two - no solution'
      ans2 = ans2 * sol
    end do
    print '("10 Part 2: ",i0,l2)', ans2, ans2==670680000_i8
  end subroutine day2610


  subroutine astar(board, sol)
    type(board_t), intent(in) :: board
    integer, intent(out) :: sol

    type(stack_of_states_t), allocatable :: unprocessed_states(:)
    integer, parameter :: MAXSOL = 4000
    integer :: min_nonzero_id, states_counter, i, k, states_processed
    integer :: max_states_in_queue
    type(trie_t) :: visited
    type(state_t) :: current, next
    logical :: is_known


    ! bucket-stack of unprocessed states
    allocate(unprocessed_states(MAXSOL))
    states_counter = 0
    states_processed = 0
    max_states_in_queue = 0
    ! trie of visited states
    call visited%init(size(board%flat_dist))
    ! the best solution
    sol = huge(sol)

    ! insert initial state
    current%cost_so_far = 0
    current%flatpos_r = board%flat_pos_r
    call unprocessed_states(current%optimistic_cost_estimate(board))%push(current)
    states_counter = states_counter + 1
    min_nonzero_id = current%optimistic_cost_estimate(board)

    MAINLOOP: do while (states_counter > 0)

      if (states_counter > max_states_in_queue) max_states_in_queue = states_counter
      
      do ! find and pop-out the most promissing state
        if (unprocessed_states(min_nonzero_id)%empty()) then
          min_nonzero_id = min_nonzero_id + 1
          if (min_nonzero_id > size(unprocessed_states)) error stop &
            'internal error - no more states in unprocessed_states'
          cycle
        end if
        call unprocessed_states(min_nonzero_id)%pop(current)
        states_counter = states_counter - 1
        exit
      end do
      states_processed = states_processed + 1

      ! we can drop all states that are worse than our solution
      if (current%optimistic_cost_estimate(board) >= sol) exit MAINLOOP

      ! reject if we visited this state
      call visited%insert(current%flatpos_r, is_known)
      if (is_known) cycle

      do k=1, 4
        call current%next_state(k, board, next)
        ! reject if worse than the already known solution
        if (next%optimistic_cost_estimate(board) >= sol) cycle
        ! improve the solution if better solution found
        if (next%is_target(board)) then
          if (next%cost_so_far < sol) sol = next%cost_so_far
          cycle
        end if
        ! store the state to visit it later
        associate(g=>next%optimistic_cost_estimate(board))
          if (g > size(unprocessed_states)) error stop &
              'exceeded the size of our bucket queue'
          call unprocessed_states(g)%push(next)
          if (g < min_nonzero_id) min_nonzero_id = g ! unlikely
          states_counter = states_counter + 1
        end associate
      end do
    end do MAINLOOP

    print '("A* - ",i0," states processed, ",i0," maximum queue size")', &
        states_processed, max_states_in_queue
    print '("A* minimum cost ",i0)', sol
  end subroutine astar


  integer(i8) function part_one(boards)
    type(board_t), intent(in) :: boards(:) 

    integer(i8), allocatable :: region_value(:)
    integer :: i, j

    allocate(region_value(size(boards)), source=0_i8)
    do i=1, size(boards)
      do j=1, size(boards(i)%pos_r,2)
        associate (irow=>boards(i)%pos_r(1,j), jcol=>boards(i)%pos_r(2,j))
          region_value(i) = region_value(i) + boards(i)%dist(irow,jcol)
        end associate
      end do
    end do
    part_one = product(region_value)
  end function part_one


  subroutine build_addresses(this)
    type(board_t), intent(inout) :: this

    integer :: current_addr, i, j, k, ingb, jngb
    integer, allocatable :: addr(:,:)

    allocate(addr(size(this%map,1),size(this%map,2)), source=NO_ACCESS)
    current_addr = 0
    do i=1, size(this%map,1)
    do j=1, size(this%map,2)
      if (this%map(i,j)=='#') cycle
      current_addr = current_addr + 1
      addr(i,j) = current_addr
    end do
    end do

    allocate(this%flat_dist(current_addr))
    allocate(this%next(4,current_addr))
    do i=2, size(this%map,1)-1
    do j=2, size(this%map,2)-1
      if (addr(i,j)==NO_ACCESS) cycle
      this%flat_dist(addr(i,j)) = this%dist(i,j)
      do k=1, 4
        ingb = i + DIRS(1,k)
        jngb = j + DIRS(2,k)
        if (addr(ingb,jngb)==NO_ACCESS) then
          this%next(k,addr(i,j)) = addr(i,j)
        else
          this%next(k,addr(i,j)) = addr(ingb,jngb)
        end if
      end do
    end do
    end do

    allocate(this%flat_pos_r(size(this%pos_r,2)))
    do i=1, size(this%pos_r,2)
      this%flat_pos_r(i) = addr(this%pos_r(1,i), this%pos_r(2,i))
    end do
  end subroutine build_addresses


  subroutine calculate_distances(this)
    type(board_t), intent(inout) :: this

    integer :: irow, jcol, ksh, cnt, idist, k, ingb, jngb
    integer :: multipaths
    integer, allocatable :: dist_full(:,:,:)

    allocate( &
      dist_full(size(this%pos_s,2), size(this%map,1), size(this%map,2)), &
      source = huge(dist_full))
    do ksh=1, size(this%pos_s,2)
      dist_full(ksh, this%pos_s(1,ksh), this%pos_s(2,ksh)) = 0
    end do

    idist = 0
    cnt = -1
    do while(cnt/=0)
      cnt = 0
      do irow=2, size(this%map,1)-1
      do jcol=2, size(this%map,2)-1
      do ksh=1, size(this%pos_s,2)
        if (dist_full(ksh, irow, jcol) /= idist) cycle
        do k=1, 4
          ingb = irow + DIRS(1,k)
          jngb = jcol + DIRS(2,k)
          if (this%map(ingb,jngb)/='#' .and. &
              dist_full(ksh,ingb,jngb)==huge(dist_full)) then
            dist_full(ksh,ingb,jngb) = idist+1
            cnt = cnt + 1
          end if
        end do
      end do
      end do
      end do
      idist = idist + 1
    end do
    multipaths = count(count(dist_full/=huge(dist_full),dim=1)>1)
print *, 'maximum distance from shelter ', idist
print *, 'tiles reachable from 2 or more shelters ', multipaths
    if (multipaths/=0) error stop 'shelter reachable areas intersect'

    allocate(this%dist(size(this%map,1), size(this%map,2)))
    this%dist = minval(dist_full, dim=1)
  end subroutine calculate_distances


  subroutine parse_input(file, boards)
    character(len=*), intent(in) :: file
    type(board_t), intent(out), allocatable :: boards(:)

    type(string_t), allocatable :: lines(:)
    integer, allocatable :: reg_breaks(:)
    integer :: ireg, i, j, k, maxlen

    lines = read_strings(file)
    reg_breaks = [0]
    maxlen = 0

    ! Empty lines mark division between regions 
    do i=1, size(lines)
      if (len(lines(i)%str)==0) reg_breaks = [reg_breaks, i]
      if (len(lines(i)%str)>maxlen) maxlen = len(lines(i)%str)
    end do
    reg_breaks = [reg_breaks, size(lines)+1]
    allocate(boards(size(reg_breaks)-1))

    REGLOOP: do ireg=1, size(reg_breaks)-1
      allocate(boards(ireg)%map( &
          reg_breaks(ireg+1)-reg_breaks(ireg)-1, &
          len(lines(reg_breaks(ireg)+1)%str)), source='.' )
      allocate(boards(ireg)%pos_r(2,0), boards(ireg)%pos_s(2,0))

      do j=reg_breaks(ireg)+1, reg_breaks(ireg+1)-1
        do k=1, len(lines(j)%str)
          boards(ireg)%map(j-reg_breaks(ireg),k) = lines(j)%str(k:k)
          select case(lines(j)%str(k:k))
          case('.', '#')
            continue ! do nothing
          case('@')
            call add_position(boards(ireg)%pos_r, j-reg_breaks(ireg), k)
          case('S')
            call add_position(boards(ireg)%pos_s, j-reg_breaks(ireg), k)
          case default
            error stop 'invalid character in the file'
          end select
        end do
      end do
    end do REGLOOP
print *, 'regions ', size(boards)

    do ireg=1, size(boards)
     !do i=1, size(boards(ireg)%map,1)
     !  print '(*(a))', (boards(ireg)%map(i,j), j=1, size(boards(ireg)%map,2))
     !end do
     !print *
print *, 'board size ', size(boards(ireg)%map)
print *, 'robots count ', size(boards(ireg)%pos_r,2) 
    end do
  end subroutine parse_input


  subroutine add_position(pos, i, j)
    integer, intent(inout), allocatable :: pos(:,:)
    integer, intent(in) :: i, j

    integer :: n
    integer, allocatable :: tmp(:,:)
    n = size(pos,2)
    allocate(tmp(2,n+1))
    tmp(:, 1:n) = pos
    tmp(1, n+1) = i
    tmp(2, n+1) = j
    call move_alloc(tmp, pos)
  end subroutine add_position


  ! ----------------------------
  ! Trie to store visited states
  ! ----------------------------
  subroutine trie_init(this, nvals)
    class(trie_t), intent(inout) :: this
    integer, intent(in) :: nvals

    integer, parameter :: INIT_COLS = 500

    if (allocated(this%arr)) deallocate(this%arr)
    allocate(this%arr(nvals, max(1,INIT_COLS)))
    this%arr(:,1) = NULL
    this%ncol = 1
  end subroutine trie_init


  subroutine trie_newcol(this, ncol)
    class(trie_t), intent(inout) :: this
    integer, intent(out) :: ncol

    integer, allocatable :: tmp(:,:)

    if (this%ncol==huge(this%arr)) error stop 'trie - overflow'

    if (size(this%arr,2) == this%ncol) then
      allocate(tmp(size(this%arr,1), size(this%arr,2)*2))
      tmp(:,1:this%ncol) = this%arr
      call move_alloc(tmp, this%arr)
    else if (size(this%arr,2) < this%ncol) then
      error stop 'impossible branch'
    end if
    this%ncol = this%ncol + 1
    this%arr(:,this%ncol) = NULL 
    ncol = this%ncol
  end subroutine trie_newcol


  subroutine trie_insert(this, vec, exists)
    class(trie_t), intent(inout) :: this
    integer, intent(in) :: vec(:)
    logical, intent(out) :: exists

    integer :: i
    integer :: current_col, new_col

    exists = .true. ! until found otherwise
    current_col = 1
    do i=1, size(vec)
      if (vec(i)>size(this%arr,1) .or. vec(i)<1) error stop &
          'trie_insert - invalid item in vec'
      if (this%arr(vec(i), current_col) > NULL) then
        ! follow existing path
        current_col = this%arr(vec(i), current_col)
      else if (this%arr(vec(i), current_col) == LEAF_END) then
        if (i/=size(vec)) error stop 'trie_insert - LEAF_END foud too early'
        ! we reached the leaf, meaning the vector exists
      else
        ! make a new path
        exists = .false.
        if (i < size(vec)) then
          call trie_newcol(this, new_col)
          this%arr(vec(i), current_col) = new_col
          current_col = new_col
        else
          this%arr(vec(i), current_col) = LEAF_END
        end if
      end if
    end do
  end subroutine trie_insert


  ! --------------------------------------------
  ! Buckets of states to store the working queue
  ! --------------------------------------------
  pure subroutine stack_of_states_push(this, state)
    class(stack_of_states_t), intent(inout) :: this
    type(state_t), intent(in) :: state

    type(state_t), allocatable :: tmp(:)

    if (.not. allocated(this%stack)) then
      allocate(this%stack(0))
      this%nitems = 0
    end if
    if (this%nitems >= size(this%stack)) then
      allocate(tmp(max(1,2*size(this%stack))))
      tmp(1:this%nitems) = this%stack
      call move_alloc(tmp, this%stack)
    end if
    this%nitems = this%nitems + 1
    this%stack(this%nitems) = state
  end subroutine stack_of_states_push


  pure subroutine stack_of_states_pop(this, state)
    class(stack_of_states_t), intent(inout) :: this
    type(state_t), intent(out) :: state

    if (this%nitems > 0) then
      state = this%stack(this%nitems)
      this%nitems = this%nitems - 1
    else
      error stop 'stack_of_states_pop - empty stack'
    end if
  end subroutine stack_of_states_pop


  pure function stack_of_states_empty(this) result(empty)
    class(stack_of_states_t), intent(in) :: this
    logical :: empty

    if (.not. allocated(this%stack)) then
      empty = .true.
    else
      empty = this%nitems == 0
    end if
  end function stack_of_states_empty


  ! ------------------------
  ! Procedures for the state - specific to the problem solved
  ! ------------------------
  pure function optimistic_cost_estimate(this, board) result(g)
    class(state_t), intent(in) :: this
    type(board_t), intent(in) :: board
    integer :: g

    integer :: i, max_estimate, dist_to_shelter

    max_estimate = -1
    do i=1, size(this%flatpos_r)
      dist_to_shelter = board%flat_dist(this%flatpos_r(i))
      if (dist_to_shelter > max_estimate) max_estimate = dist_to_shelter
    end do
    g = this%cost_so_far + max_estimate
  end function optimistic_cost_estimate


  pure logical function is_target(this, board)
    class(state_t), intent(in) :: this
    type(board_t), intent(in) :: board

    is_target = all(board%flat_dist(this%flatpos_r)==0)
  end function is_target


  pure subroutine next_state(this, k, board, next)
    class(state_t), intent(in) :: this
    integer, intent(in) :: k
    type(board_t), intent(in) :: board
    type(state_t), intent(inout) :: next

    integer :: i

    next = this
    next%cost_so_far = next%cost_so_far + 1
    do i=1, size(this%flatpos_r)
      next%flatpos_r(i) = board%next(k, this%flatpos_r(i))
    end do
  end subroutine next_state


  pure subroutine state_assign_state(new, old)
    type(state_t), intent(inout) :: new
    class(state_t), intent(in) :: old

    new%cost_so_far = old%cost_so_far
    if (allocated(new%flatpos_r)) then
      if (size(new%flatpos_r)/=size(old%flatpos_r)) deallocate(new%flatpos_r)
    end if
    if (.not. allocated(new%flatpos_r)) allocate(new%flatpos_r(size(old%flatpos_r)))
    new%flatpos_r(1:size(new%flatpos_r)) = old%flatpos_r
  end subroutine

end module day2610_mod