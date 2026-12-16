module day2607_mod
  use iso_fortran_env, only : I8 => int64
  use parse_mod, only : string_t, read_strings, split
  implicit none

  integer, parameter :: TYPE_2P_RELATIVE=1, TYPE_3P_MIDDLE=2
  integer(I8), parameter :: ARITHMFAC = 2_I8**1

  type node_t
    logical :: xy_known = .false.
    integer(I8) :: xy(2)
    type(string_t) :: name
  end type node_t

  type instruction_t
    integer :: type
    logical :: used = .false.
    integer(I8) :: delta_xy(2) ! xyB = xyA + delta_xy
    integer :: ids(3) = 0
    integer :: lineno
  end type instruction_t


contains
  subroutine day2607(file)
    character(len=*), intent(in) :: file

    type(string_t), allocatable :: lines(:)
    type(node_t), allocatable :: nodes(:)
    type(instruction_t), allocatable :: instructions(:)
    character(len=11) :: ans1, ans2
    integer :: shovel_id, i, bigx_id, j
    integer(I8), allocatable :: A(:,:), b(:,:), sol(:,:)
    logical, allocatable :: is_free(:), is_undetermined(:)

    lines = read_strings(file)
    nodes = read_nodes(lines)
    instructions = read_instructions(lines, nodes)
!print *, 'lines / nodes / instructions ', size(lines), size(nodes), size(instructions)
!print '("Expecting ",i0," free variables")', size(nodes)-size(lines)

    shovel_id = name2id('SHOVEL', nodes)
    bigx_id = name2id('X', nodes)

    call build_ae_system(nodes, instructions, A, b)
    call solve_ae_system(A, b, is_free, is_undetermined, sol)
!print *, is_free(shovel_id), is_free(bigx_id), is_undetermined(shovel_id), is_undetermined(bigx_id)
print '("solve_ae: ",i0," free and ",i0," undetermined positions")', count(is_free), count(is_undetermined)

    ! propagation algorithm that is unable to determine the X
    do
      call improve_positions(instructions, nodes, i)
      if (i==0) exit
    end do
print *, 'propagation: shovel is at  ', nodes(shovel_id)%xy/ARITHMFAC,  nodes(shovel_id)%xy_known

!print '("Not known positions ",i0)', count(.not. nodes%xy_known)
!print *, count(nodes%xy_known .and. is_free) ! should be zero
!print *, "Known but undetermined:", &
!    count(nodes%xy_known .and. is_undetermined)
!print *, "Unknown but determined:", &
!    count(.not. nodes%xy_known .and. .not. is_undetermined)

print *, 'shovel solution: ',sol(:,shovel_id)/ARITHMFAC
print *, 'big X solution:  ',sol(:,bigx_id)/ARITHMFAC

    write(ans2,'(i0,",",i0)') int(sol(:,bigx_id)/ARITHMFAC)
    write(ans1,'(i0,",",i0)') int(sol(:,shovel_id)/ARITHMFAC)

    print '("07 Part 1: ",a,l2)',ans1, ans1=='11165,19104'
    print '("07 Part 2: ",a,l2)',ans2, ans2=='11999,14259'
  end subroutine day2607


  subroutine build_ae_system(nodes, instructions, A, b)
    type(node_t), intent(in) :: nodes(:)
    type(instruction_t), intent(in) :: instructions(:)
    integer(i8), allocatable, intent(out) :: A(:,:), b(:,:)

    integer :: ncol, nrow, jcol, irow, i

    ! each unused instruction and known position forms an linear equation
    nrow = count(nodes%xy_known) + count(.not. instructions%used)
    ! each node is an unknown
    ncol = size(nodes)
    allocate(A(nrow, ncol), source=0_I8)
    allocate(b(2,nrow), source=0_I8)
    irow = 0
    ! Add known positions first...
    do i=1, size(nodes)
      if (.not. nodes(i)%xy_known) cycle
      ! example "A is at 10606,13707"
      irow = irow + 1 
      A(irow, i) = 1
      b(:,irow) = nodes(i)%xy
    end do

    ! ...and unused instructions then
    do i = 1, size(instructions)
      if (instructions(i)%used) cycle
      irow = irow + 1

      if (instructions(i)%ids(1)==instructions(i)%ids(2) .or. &
          instructions(i)%ids(2)==instructions(i)%ids(3) .or. &
          instructions(i)%ids(3)==instructions(i)%ids(1)) &
          error stop 'same node reference within single instruction'

      select case(instructions(i)%type)
      case(TYPE_3P_MIDDLE)   ! example "A is between B and C"
        if (any(instructions(i)%ids==0)) error stop '3P instruction invalid reference'
        ! 2*Axy -Bxy -Cxy = 0 
        a(irow, instructions(i)%ids(1)) = 2
        a(irow, instructions(i)%ids(2)) = -1
        a(irow, instructions(i)%ids(3)) = -1
      case(TYPE_2P_RELATIVE) ! example "A is +17,-161 from B"
        if (any(instructions(i)%ids(1:2)==0)) error stop '2P instruction invalid reference'
        ! Axy - Bxy = delta_xy
        a(irow, instructions(i)%ids(1)) = 1
        a(irow, instructions(i)%ids(2)) = -1 
        b(:,irow) = instructions(i)%delta_xy
      case default 
        error stop 'invalid type'
      end select
    end do
    if (irow /= size(A,1)) error stop 'build_ae_system - defensive check failed'
  end subroutine build_ae_system


  subroutine solve_ae_system(A, b, is_free, is_undetermined, sol)
! TODO implement Bareiss algorithm for integer matrices
    integer(I8), intent(inout) :: A(:,:), b(:,:)
    logical, intent(out), allocatable :: is_free(:),  is_undetermined(:)
    integer(I8), intent(out), allocatable :: sol(:,:)

    integer :: nrow, ncol, irow, jcol, ipiv, j 
    integer(I8) :: Apiv, Amain

    nrow = size(A,1)
    ncol = size(A,2)
    if (size(b,1)/=2 .or. size(b,2)/=nrow) error stop 'solve_ae_system - invalid dimensions'
    allocate(is_free(ncol), is_undetermined(ncol))

    ! Gaussian Elimination
    irow = 1
    do jcol = 1, ncol
      ipiv = find_pivot(A(irow:, jcol))
      if (ipiv==0) then
        is_free(jcol) = .true.
        cycle ! nothing to do with this column
      end if
      is_free(jcol) = .false.
      call swap_rows(A, b, irow, ipiv + irow - 1)
      Apiv = A(irow, jcol)
      do j=irow+1, nrow
        if (A(j,jcol)==0) cycle
        if (any(mod(A(irow,jcol:)*A(j,jcol), Apiv)/=0_I8)) then
          error stop 'non-integer division'
        else if (any(mod(b(:,irow)*A(j,jcol), Apiv)/=0_I8)) then
          error stop 'non-integer division in b'
        end if
        ! subtract A(j,jcol)/Apiv of pivot row from each subsequent rows
        Amain = A(j,jcol)
        b(:,j) = b(:,j) - b(:,irow)*Amain / Apiv
        A(j,jcol:) = A(j,jcol:) - A(irow,jcol:) * Amain / Apiv
      end do
      irow = irow + 1
      if (irow > nrow) exit
    end do
    is_free(jcol+1:ncol) = .true.

    ! any remaining rows represent "duplicit instructions"
    do irow = irow, nrow
      if (any(a(irow,:)/=0)) &
        error stop 'solve_ae - elimination internal error'
      if (any(b(:,irow)/=0)) &
        error stop 'solve_ae - no solution due to inconsistency'
    end do

    ! back_elimination
    irow = count(.not. is_free) ! rank of matrix
    do jcol=ncol,1,-1
      if (is_free(jcol)) cycle
      Apiv = a(irow,jcol)
      if (Apiv==0) error stop 'pivot misplaced in back_elimination'
      do j=irow-1,1,-1
        if (a(j,jcol)==0) cycle
        ! subtract A(j,jcol)/Apiv of pivot row from each previous rows
        Amain = A(j,jcol) ! TODO add integer division check
        b(:,j) = b(:,j) - b(:,irow)*Amain / Apiv
        A(j,jcol:) = A(j,jcol:) - A(irow,jcol:) * Amain / Apiv
      end do
      irow = irow - 1
    end do

    ! back_substitution
    is_undetermined = .false.
    allocate(sol(2,ncol), source=0_I8)
    irow = count(.not. is_free) ! rank of matrix
    do jcol=ncol,1,-1
      if (is_free(jcol)) then
        is_undetermined(jcol)=.true.
        cycle
      end if
      if (count(A(irow,jcol:)/=0)>1) is_undetermined(jcol) = .true.
      sol(:,jcol) = b(:,irow)
      do j=ncol,jcol+1,-1
        sol(:,jcol) = sol(:,jcol) - a(irow,j)*sol(:,j)
        if (a(irow,j)/=0 .and. is_free(j)) is_undetermined(jcol) = .true.
      end do
      sol(:,jcol) = sol(:,jcol) / a(irow, jcol)
      irow = irow - 1
    end do
  end subroutine solve_ae_system


  pure integer function find_pivot(col) result(ipiv)
    integer(I8), intent(in) :: col(:)

    integer :: i

    ipiv = 0
    do i=1, size(col)
      if (col(i)==0) cycle
      if (ipiv /= 0) then 
        ! unlike in real system, the lowest absolute value pivot is preferrable
        if (abs(col(i))<abs(col(ipiv))) ipiv = i
      else 
        ipiv = i
      end if
    end do
  end function find_pivot


  pure subroutine swap_rows(A, b, i, j)
    integer(I8), intent(inout) :: A(:,:), b(:,:)
    integer, intent(in) :: i, j

    integer(I8) :: tmp_row(size(A,2)), tmp_b(2)

    tmp_row = A(i,:);   tmp_b = b(:,i)
    A(i,:) = A(j,:);    b(:,i) = b(:,j)
    A(j,:) = tmp_row;   b(:,j) = tmp_b
  end subroutine swap_rows


  subroutine improve_positions(instructions, nodes, improved)
    type(instruction_t), intent(inout) :: instructions(:)
    type(node_t), intent(inout) :: nodes(:)
    integer, intent(out) :: improved

    integer :: i, unknown
    logical :: flags(3)

    improved = 0
    do i=1, size(instructions)
      if (instructions(i)%used) cycle
      associate(ids=>instructions(i)%ids)

        select case(instructions(i)%type)
        case(TYPE_2P_RELATIVE)
          flags(1:2) = [nodes(ids(1))%xy_known, nodes(ids(2))%xy_known]
          if (count(flags(1:2))<1) cycle
          instructions(i)%used = .true.
          if (count(flags(1:2))==2) then
            print *, 'instruction seems duplicit'
            cycle
          end if
          improved = improved + 1
          if (.not. flags(1)) then ! example: A is -91,+60 from B
            nodes(ids(1))%xy = nodes(ids(2))%xy + instructions(i)%delta_xy
            nodes(ids(1))%xy_known = .true.
          else
            nodes(ids(2))%xy = nodes(ids(1))%xy - instructions(i)%delta_xy
            nodes(ids(2))%xy_known = .true.
          end if

        case(TYPE_3P_MIDDLE)
          flags = [nodes(ids(1))%xy_known, nodes(ids(2))%xy_known, nodes(ids(3))%xy_known]
          if (count(flags)<2) cycle
          instructions(i)%used = .true.
          if (count(flags)==3) then
            print *, 'instruction seems duplicit'
            cycle
          end if
          improved = improved + 1
          if (.not. flags(1)) then ! example: A is between B and C
            associate(xy1=>nodes(ids(2))%xy, xy2=>nodes(ids(3))%xy)
              if (any(mod(xy1+xy2, 2_I8)/=0)) then
                print *, 'mp not exists ', xy1, xy2
                print ('(3(a,1x))'), nodes(ids(1))%name%str, nodes(ids(2))%name%str, nodes(ids(3))%name%str
                error stop 'integer middle point not exists'
              end if
              nodes(ids(1))%xy = (xy1 + xy2) / 2
            end associate
            if (nodes(ids(1))%xy_known) error stop 'aaa'
            nodes(ids(1))%xy_known = .true.
          else if (.not. flags(2)) then ! B is A + (A-C)
            associate(xyA=>nodes(ids(1))%xy, xyC=>nodes(ids(3))%xy)
              nodes(ids(2))%xy = xyA + (xyA - xyC)
            end associate
            if (nodes(ids(2))%xy_known) error stop 'aaa'
            nodes(ids(2))%xy_known = .true.
          else if (.not. flags(3)) then ! C is A + (A-B)
            associate(xyA=>nodes(ids(1))%xy, xyB=>nodes(ids(2))%xy)
              nodes(ids(3))%xy = xyA + (xyA - xyB)
            end associate
            if (nodes(ids(3))%xy_known) error stop 'aaa'
            nodes(ids(3))%xy_known = .true.
          end if
        case default
          error stop 'invalid instruction type'
        end select

      end associate
    end do
  end subroutine improve_positions


  function read_instructions(lines, nodes) result(instructions)
    type(string_t), intent(in) :: lines(:)
    type(node_t), intent(in) ::  nodes(:)
    type(instruction_t), allocatable :: instructions(:)

    integer :: i, n, ios
    type(string_t), allocatable :: tokens(:)
    type(instruction_t), allocatable :: tmp(:)

    allocate(tmp(size(lines)))
    n = 0
    do i=1, size(lines)
      call split(lines(i)%str, ' ', tokens)
      if (size(tokens)<4) error stop 'invalid syntax - too short'
      if (tokens(2)%str /= 'is') error stop 'invalid syntax - is expected'
      n = n + 1

      select case(tokens(3)%str)
      case('at')      ! example: A is at 10606,13707
        n = n - 1     ! already used in read_nodes

      case('between') ! example: SHOVEL is between F and C
        if (size(tokens)<6) error stop 'invalid syntax - 6 words expected'
        if (tokens(5)%str/='and') error stop 'invalid syntax - and expected'
        tmp(n)%type = TYPE_3P_MIDDLE
        tmp(n)%used = .false.
        tmp(n)%ids(1) = name2id(tokens(1)%str, nodes)
        tmp(n)%ids(2) = name2id(tokens(4)%str, nodes)
        tmp(n)%ids(3) = name2id(tokens(6)%str, nodes)
        if (any(tmp(n)%ids==0)) error stop 'read_instructions - some names not known'
        tmp(n)%lineno = i

      case default    ! example: C is -91,+60 from D
        if (size(tokens)<5) error stop 'invalid syntax - 5 words expected'
        if (tokens(4)%str/='from') error stop 'invalid syntax - from expected'

        tmp(n)%type=TYPE_2P_RELATIVE
        tmp(n)%used = .false.
        tmp(n)%ids(1) = name2id(tokens(1)%str, nodes)
        tmp(n)%ids(2) = name2id(tokens(5)%str, nodes)
        read(tokens(3)%str,*,iostat=ios) tmp(n)%delta_xy
        tmp(n)%delta_xy = tmp(n)%delta_xy * ARITHMFAC
        if (ios /= 0) error stop 'could not read relative position'
        if (any(tmp(n)%ids(1:2)==0)) error stop 'read_instructions - some names not known'
        tmp(n)%lineno = i
      end select
    end do

    allocate(instructions(1:n))
    instructions = tmp(1:n)
  end function read_instructions


  function read_nodes(lines) result(nodes)
    type(string_t), intent(in) :: lines(:)
    type(node_t), allocatable :: nodes(:)
!
! read and collect all node names from the file
! return array of nodes
!
    integer :: i, j, n, ids(3), nids, nameids(3), ios
    type(string_t), allocatable :: tokens(:)
    type(node_t), allocatable :: tmp(:)

    allocate(tmp(3*size(lines))) ! each line can reference 3 nodes at maxiumum
    n = 0

    do i=1, size(lines)
      call split(lines(i)%str, ' ', tokens)
      if (size(tokens)<4) error stop 'syntax error - at least for words expected'
      if (tokens(2)%str/='is') error stop 'syntax error - ''is'' as second word expected'

      ids = 0

      select case(tokens(3)%str)
      case('at') ! A is at 10606,13707
        nids = 1
        ids(1) = name2id(tokens(1)%str, tmp(1:n))
        nameids = [1, 0, 0]

      case('between') ! D is between E and B
        if (size(tokens)<6) error stop 'syntax error - at 6 words expected'
        nids = 3
        ids(1) = name2id(tokens(1)%str, tmp(1:n))
        ids(2) = name2id(tokens(4)%str, tmp(1:n))
        ids(3) = name2id(tokens(6)%str, tmp(1:n))
        nameids = [1, 4, 6]

      case default ! B is +17,-161 from A
        if (size(tokens)<5) error stop 'syntax error - at 5 words expected'
        nids = 2
        ids(1) = name2id(tokens(1)%str, tmp(1:n))
        ids(2) = name2id(tokens(5)%str, tmp(1:n))
        nameids = [1, 5, 0]
      end select

      do j=1, nids ! add not yet existing nodes
        if (ids(j)/=0) cycle
        n = n + 1
        ids(j) = n
        tmp(n)%name = tokens(nameids(j))
        tmp(n)%xy_known = .false.
      end do

      ! for single node refernce add also its position
      if (nids > 1) cycle
      read(tokens(4)%str,*,iostat=ios) tmp(ids(1))%xy
      if (ios /= 0) error stop 'could not read position'
      tmp(ids(1))%xy = tmp(ids(1))%xy * ARITHMFAC
      tmp(ids(1))%xy_known = .true.
    end do

    allocate(nodes(n))
    nodes = tmp(1:n)
  end function read_nodes


  pure logical function name_exists(name, nodes) result(exists)
    character(len=*), intent(in) :: name
    type(node_t), intent(in) :: nodes(:)

    exists = name2id(name, nodes) /= 0
  end function name_exists


  pure integer function name2id(name, nodes) result(id)
    character(len=*), intent(in) :: name
    type(node_t), intent(in) :: nodes(:)
!
! Return index of node with the given name or "0" if such node does not exist
!
    integer :: i
    id = 0
    do i=1, size(nodes)
      if (name == nodes(i)%name%str) exit
    end do
    if (i <= size(nodes)) id = i
  end function name2id


  subroutine print_instruction(this, nodes)
    type(instruction_t), intent(in) :: this
    type(node_t), intent(in) :: nodes(:)

    type(string_t) :: names(3)
    logical :: known(3)
    integer :: i

    names(1) = string_t('nil')
    names(2) = string_t('nil')
    names(3) = string_t('nil')
    known = .false.
    do i=1, this%type+1
      names(i) = nodes(this%ids(i))%name
      known(i) = nodes(this%ids(i))%xy_known
    end do
    print '(l1,1x,"type ",i0," nodes: ",3(l1,1x,a,2x))', &
      this%used, this%type, (known(i),names(i)%str,i=1,3)
  end subroutine
end module day2607_mod
