! Implementation of a priority queue to store [row, col] positions
!
! Advanced Programming Course, 2026
! grofz@vscht.cz
!
!  ___________________________________________________________________________
! | ** EXAMPLE OF USE **                                                      |
! |                                                                           |
! | use pqueue_mod                                                            |
! |                                                                           |
! | type(pqueue_t) :: q                                                       |
! | integer :: item(2), priority                                              |
! |                                                                           |
! | call q%initialize(nrows=10, ncols=15) ! initialize the queue              |
! |                                                                           |
! ! call q%insert(item=[1,2], priority=2) ! insert [1,2] with higher priority |
! ! call q%insert(item=[3,4], priority=4) ! insert [3,4] with lower priority  |
! |                                                                           |
! | call q%update(item=[3,4], new_priority=1) ! incerease priority of [3,4]   |
! |                                                                           |
! | if (q%size()>0) call q%top(item, priority)                                |
! |   !  pop the item with highest priority from the queue                    |
! |   ! "item" should be [3,4] and "priority" should be 1                     |
! |   ! "priority" argument is optional                                       |
! |                                                                           |
! | ! insert [5,6] with priority "3" or set priority to "3" if [5,6] exists   |
! | if (q%exists([5,6])) then                                                 |
! |   call q%update([5,6], 3)                                                 |
! | else                                                                      |
! |   call q%insert([5,6], 3)                                                 |
! | end if                                                                    |
! |                                                                           |
! | ! clear the queue, reset its maximum size. however, no explicit           |! | ! queue finalization is needed                                            |
! | call q%initialize(nrows=12, ncols=32)                                     |
!  ___________________________________________________________________________


module pqueue_mod
  use iso_fortran_env, only : error_unit
  implicit none(type, external)
  private

  integer, parameter :: NDIM = 2, NOT_EXISTS = 0, IDROW=1, IDCOL=2

  !
  ! This priority queue stores a [row, col] item
  ! (i.e. item is a rank-1, size-2 array of integers) with priority "p"
  ! (lower value of "p" means higher priority)
  ! The allowed range of "row" and "col" values is limited to non-zero
  ! integers from "1" to "nrows" and "ncols", respectivelly. The values
  ! of "nrows" and "ncols" must be specified at queue initialization and
  ! can not be changed later.
  !
  type, public :: pqueue_t
    private
    integer, allocatable :: ids(:)
      ! a hash-map keeping track of item's position in "items" and "priorities"
      ! arrays
    integer, allocatable :: items(:,:)
      ! the heap mirroring "priorities" heap
    integer, allocatable :: priorities(:)
      ! the min-heap of priorities
    integer :: n = 0
      ! the actual number of items in the queue
    integer :: nrows = 0
    integer :: ncols = 0
      ! to denote the allowed range of items values
      ! specified at initialization and being unmutable
  contains
    procedure :: insert, top, peek_top, update, exists, validize
    procedure :: size => pqueue_size
    procedure :: initialize => pqueue_initialize
  end type

contains

  pure subroutine pqueue_initialize(this, nrows, ncols)
    class(pqueue_t), intent(inout) :: this
    integer, intent(in) :: nrows, ncols
!
! The queue must be initialized before use.
! "nrows" and "ncols" specify the allowed range of [row, col] items.
!
    if (allocated(this%ids)) deallocate(this%ids)
    allocate(this%ids(nrows*ncols), source = NOT_EXISTS)
    if (allocated(this%items)) deallocate(this%items)
    allocate(this%items(NDIM,nrows*ncols))
    if (allocated(this%priorities)) deallocate(this%priorities)
    allocate(this%priorities(nrows*ncols))
    this%n = 0
    this%nrows = nrows
    this%ncols = ncols
  end subroutine


  pure logical function isvalid_item(this, item) result(isvalid)
    class(pqueue_t), intent(in) :: this
    integer, intent(in) :: item(NDIM)
!
! Return .true. if item components are within the allowed range.
!
    isvalid = item(IDROW) > 0 .and. item(IDROW) <= this%nrows .and. &
              item(IDCOL) > 0 .and. item(IDCOL) <= this%ncols
  end function


  pure integer function rc2p(this, item) result(pos)
    type(pqueue_t), intent(in) :: this
    integer, intent(in) :: item(NDIM)
!
! Convert from rank-2 to rank-1 indexing.
!
    pos = (item(IDCOL)-1)*this%nrows + item(IDROW)
  end function


  pure function p2rc(this, pos) result(item)
    type(pqueue_t), intent(in) :: this
    integer, intent(in) :: pos
    integer :: item(NDIM)
!
! Convert from rank-1 to rank-2 indexing. It is used only for validation
! purposes.
!
    item(IDCOL) = ((pos-1)/this%nrows)+1
    item(IDROW) = mod(pos, this%nrows)
  end function


  pure logical function exists(this, item)
    class(pqueue_t), intent(in) :: this
    integer, intent(in) :: item(NDIM)
!
! Return .true. if item is present in the queue.
!
    integer :: id

    if (isvalid_item(this, item)) then
      id = rc2p(this, item)
      exists = this%ids(id) /= NOT_EXISTS
    else
      ! invalid input is silently ignored
      exists = .false.
    end if
  end function


  pure subroutine swap(this, i, j)
    type(pqueue_t), intent(inout) :: this
    integer, intent(in) :: i, j
!
! Swap heap elements ("items" and "priorities" arrays) at "i" and "j"
! positions and reflect this change in the hash-map ("ids").
!
    integer :: tmp(NDIM), idi, idj

    ! find positions of items in the hash-map
    idi = rc2p(this, this%items(:,i))
    if (this%ids(idi) /= i) error stop 'internal error for i in swap'
    idj = rc2p(this, this%items(:,j))
    if (this%ids(idj) /= j) error stop 'internal error for j in swap'

    ! swap items and priorities
    tmp = this%items(:,i)
    this%items(:,i) = this%items(:,j)
    this%items(:,j) = tmp
    tmp(1) = this%priorities(i)
    this%priorities(i) = this%priorities(j)
    this%priorities(j) = tmp(1)

    ! update hash-map
    this%ids(idi) = j
    this%ids(idj) = i
  end subroutine


  pure subroutine bubble_up(this, ind)
    type(pqueue_t), intent(inout) :: this
    integer, intent(in) :: ind
!
! Helper procedure to move items with higher priority up the heap.
!
    integer :: pari, curi

    pari = ind
    do while (pari > 1)
      curi = pari     ! current node
      pari = pari / 2 ! parent node
      if (this%priorities(curi) < this%priorities(pari)) then
        ! swap nodes if parent node has lower priority than the current node
        call swap(this, curi, pari)
      else
        exit
      end if
    end do
  end subroutine


  pure subroutine push_down(this, ind)
    type(pqueue_t), intent(inout) :: this
    integer, intent(in) :: ind
!
! Helper procedure to move items with lower priority down the heap.
!
    integer :: curi, chi, rchi

    curi = ind
    do while (curi < this%n/2 + 1)
      chi = 2*curi    ! select left child ...
      rchi = 2*curi+1
      if (rchi <= this%n) then
        ! ... or select the right child if it exists and has higher
        ! priority than the left child
        if (this%priorities(rchi) < this%priorities(chi)) chi = rchi
      end if

      if (this%priorities(chi) < this%priorities(curi)) then
        ! swap nodes if the selected child node has a higher priority than
        ! the current node
        call swap(this, chi, curi)
        curi = chi
      else
        exit
      end if
    end do
  end subroutine


  pure subroutine insert(this, item, priority)
    class(pqueue_t), intent(inout) :: this
    integer, intent(in) :: item(NDIM), priority
!
! Insert item to the queue. Throws an error if item already in queue.
! Item is added at the end of heap and then moved up to a correct position
! according to its priority.
!
    integer :: id

    if (.not. allocated(this%ids)) error stop 'insert: not initialized'
    if (.not. isvalid_item(this, item)) then
      error stop 'insert: an invalid item'
    else if (exists(this, item)) then
      error stop 'insert: item already in the queue'
    else
      this%n = this%n + 1
      if (this%n > size(this%priorities) .or. &
          this%n > size(this%items,dim=2)) error stop 'insert: too small heap'
      this%items(:,this%n) = item
      this%priorities(this%n) = priority
      ! set item's position in the hash-map
      id = rc2p(this,item)
      if (this%ids(id) == NOT_EXISTS) then
        this%ids(id) = this%n
      else
        error stop 'insert: internal error'
      end if
      call bubble_up(this, this%n)
    end if
  end subroutine insert


  pure function peek_top(this) result(top_item)
    class(pqueue_t), intent(in) :: this
    integer :: top_item(NDIM)

    if (this%n < 1) error stop 'peek_top: empty queue'
    top_item = this%items(:, 1)
  end function


  pure subroutine top(this, top_item, top_priority)
    class(pqueue_t), intent(inout) :: this
    integer, intent(out) :: top_item(NDIM)
    integer, intent(out), optional :: top_priority
!
! Pop item with the highest priority (a lowest value of "p") from the queue.
! Throws an error if queue is empty.
! The item from the heap bottom is moved to the postion of removed item and
! then moved down the queue according its priority.
!
    integer :: id

    if (this%n < 1) error stop 'top: empty queue'

    ! swap top with the last item, then copy "top" into output variables
    if (this%n /= 1) call swap(this, 1, this%n)
    top_item = this%items(:, this%n)
    if (present(top_priority)) top_priority = this%priorities(this%n)

    ! unmark removed item from the hash-map
    id = rc2p(this, top_item)
    if (this%ids(id) /= this%n) error stop 'top: internal error'
    this%ids(id) = NOT_EXISTS

    ! push-down the last item (that is now the first element in the heap)
    this%n = this%n - 1
    if (this%n > 1) call push_down(this, 1)
  end subroutine


  pure subroutine update(this, item, new_priority)
    class(pqueue_t), intent(inout) :: this
    integer, intent(in) :: item(NDIM), new_priority
!
! Update the priority of an item. A lower value of "p" means higher priority.
! Throws error if item is not in the queue.
!
    integer :: id, old_priority

    if (.not. allocated(this%ids)) error stop 'update: not initialized'
    if (.not. isvalid_item(this, item)) then
      error stop 'update: an invalid item'
    else if (.not. exists(this, item)) then
      error stop 'update: item is not in the queue'
    else
      id = this%ids(rc2p(this, item))
      old_priority = this%priorities(id)
      this%priorities(id) = new_priority
      if (new_priority < old_priority) then
        ! priority increased
        call bubble_up(this, id)
      else if (new_priority > old_priority) then
        ! priority decreased
        call push_down(this, id)
      end if
    end if
  end subroutine


  pure integer function pqueue_size(this) result (n)
    class(pqueue_t), intent(in) :: this
!
! Return the number of items in the queue.
!
    n = this%n
  end function


  pure recursive logical function valid_heap(arr, n, ind) result(valid)
    integer, intent(in) :: arr(:), n, ind
!
! Validate the heap is ordered correctly.
!
    logical :: lchi_valid, rchi_valid
    integer :: lchi, rchi

    ! heap is min-heap, if parent is not higher than any of its two
    ! children nodes
    lchi = 2*ind
    rchi = 2*ind+1
    lchi_valid = .true.
    rchi_valid = .true.
    if (lchi <= n) lchi_valid = valid_heap(arr, n, lchi) .and. &
      arr(ind) <= arr(lchi)
    if (rchi <= n) rchi_valid = valid_heap(arr, n, rchi) .and. &
      arr(ind) <= arr(rchi)
    valid = lchi_valid .and. rchi_valid
  end function


  logical function validize(this) result(valid)
    class(pqueue_t), intent(in) :: this
!
! Check the integrity of the queue structure.
!
    integer :: i

    valid = .true.
    ! check that hash-map points to correct items in "items"
    block
      integer :: item(NDIM)
      do i=1, size(this%ids)
        item = p2rc(this, i)
        if (this%ids(i) /= NOT_EXISTS) then
          if (.not. all(item == this%items(:,this%ids(i)))) valid = .false.
          ! check position is not above size of heap
          if (this%ids(i) > this%n) valid = .false.
        end if
        if (.not. valid) exit
      end do
    end block

    ! verify all items have a correct entry in "hash-map"
    block
      integer :: id
      do i=1, this%n
        id = rc2p(this, this%items(:,i))
        if (this%ids(id) /= i) valid = .false.
        if (.not. valid) exit
      end do
    end block

    ! verify priority heap is valid
    valid = valid .and. valid_heap(this%priorities, this%n, 1)
  end function

end module pqueue_mod
