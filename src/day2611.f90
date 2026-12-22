module day2611_mod
  use iso_fortran_env, only : i8=>int64 
  use parse_mod, only : string_t, read_strings, split
  implicit none

  integer, parameter :: TASK_ADD = 1, TASK_DIFF = 2
  integer, parameter :: COND_NONE = 0, COND_LT = 1, COND_GT = 2

  type instruction_t
    integer :: task, cond
    integer(i8) :: arg, cond_arg = -77_i8
  contains
    procedure :: apply => instruction_apply
  end type

  type interval_list_t
    integer(i8), allocatable :: intvals(:,:) ! columns of lo,hi
    integer :: n=0 ! number of columns used
  end type

contains
  subroutine day2611(file)
    character(len=*), intent(in) :: file

    type(instruction_t), allocatable :: instructions(:)
    integer(i8) :: acc, ans1, ans2
    type(interval_list_t) :: acc2
    integer :: i

    instructions = read_instructions(file)
    acc = 2026_i8
    do i=1, size(instructions)
      call instructions(i)%apply(acc)
    end do
    ans1 = acc
    print '("11 Part 1: ",i0,l2)', ans1, ans1== 3581454849140_i8

    ! Part 2
    call interval_list_add(acc2,  [2026_i8, 2026_i8])
    do i=size(instructions), 1, -1
      call reversely_apply_instruction(instructions(i), acc2)
      print *, i, acc2%n, interval_list_count(acc2)
    end do
    ans2 = interval_list_count(acc2)
    print '("11 Part 2: ",i0,l2)', ans2, ans2== 209163334932598_i8
  end subroutine day2611


  subroutine reversely_apply_instruction(this, acc)
    class(instruction_t), intent(in) :: this
    type(interval_list_t), intent(inout) :: acc

    type(interval_list_t) :: acc_true, acc_false, merged
    integer(i8) :: tint(2), fint(2)
    integer :: i, i1, i2

    select case(this%task)
    case(TASK_ADD)
      do i=1, acc%n
        call interval_list_add(acc_true, acc%intvals(:,i)-this%arg) 
      end do
    case(TASK_DIFF)
      do i=acc%n, 1, -1
        call interval_list_add(acc_true, &
          [this%arg-acc%intvals(2,i), this%arg-acc%intvals(1,i)]) 
      end do
    end select

    if (this%cond==COND_NONE) then
      acc = acc_true
      return
    end if

    select case(this%cond)
    case(COND_GT) ! if acc > Y
      tint = [this%cond_arg+1, huge(1_i8)]
      fint = [-huge(1_i8), this%cond_arg]
    case(COND_LT) ! if acc < Y
      tint = [-huge(1_i8), this%cond_arg-1]
      fint = [this%cond_arg, huge(1_i8)]
    end select

    ! conjugate updated solution with satisfied condition ...
    call filter_sorted(acc_true, tint)
    ! ... and unchanged solution with not satisfied condition
    acc_false = acc
    call filter_sorted(acc_false, fint)

    ! merge sorted lists together
    i1 = 1
    i2 = 1
    do while (i1 <= acc_true%n .or. i2 <= acc_false%n)
      if (i2 > acc_false%n) then
        call add_or_merge(merged, acc_true%intvals(:, i1))
        i1 = i1 + 1
      else if (i1 > acc_true%n) then
        call add_or_merge(merged, acc_false%intvals(:, i2))
        i2 = i2 + 1
      else if (acc_true%intvals(1, i1) <= acc_false%intvals(1, i2)) then
        call add_or_merge(merged, acc_true%intvals(:, i1))
        i1 = i1 + 1
      else
        call add_or_merge(merged, acc_false%intvals(:, i2))
        i2 = i2 + 1
      end if
    end do
    acc = merged
  end subroutine


  subroutine add_or_merge(list, iv)
    type(interval_list_t), intent(inout) :: list
    integer(i8), intent(in) :: iv(2)
    if (iv(1) > iv(2)) return
    if (list%n > 0) then
      if (list%intvals(2, list%n) == huge(1_i8) .or. &
          iv(1) <= list%intvals(2, list%n) + 1_i8) then
        list%intvals(2, list%n) = max(list%intvals(2, list%n), iv(2))
        return
      end if
    end if
    call interval_list_add(list, iv)
  end subroutine


  subroutine filter_sorted(list, bound)
    type(interval_list_t), intent(inout) :: list
    integer(i8), intent(in) :: bound(2)

    integer :: i, m
    integer(i8) :: iv(2)

    m = 0
    do i = 1, list%n
      iv = intervals_conjunction(list%intvals(:, i), bound)
      if (iv(1) <= iv(2)) then
        m = m + 1
        list%intvals(:, m) = iv
      end if
    end do
    list%n = m
  end subroutine filter_sorted


  subroutine interval_list_add(this, intval)
    class(interval_list_t), intent(inout) :: this
    integer(i8), intent(in) :: intval(2)

    integer(i8), allocatable :: tmp(:,:)

    ! silently ignore empty intervals
    if (intval(1)>intval(2)) return

    if (.not. allocated(this%intvals)) then
      allocate(this%intvals(2,0))
      this%n = 0
    end if

    if (this%n == size(this%intvals,2)) then
      allocate(tmp(2,max(1,2*size(this%intvals,2))))
      tmp(:,1:this%n) = this%intvals
      call move_alloc(tmp, this%intvals)
    end if
    this%n = this%n + 1
    this%intvals(:,this%n) = intval
  end subroutine interval_list_add


  pure function intervals_conjunction(a,b) result(a_and_b)
    integer(i8), intent(in) :: a(2), b(2)
    integer(i8) :: a_and_b(2)
    a_and_b(1) = max(a(1),b(1))
    a_and_b(2) = min(a(2),b(2))
  end function intervals_conjunction


  subroutine interval_print(this)
    class(interval_list_t), intent(in) :: this

    integer :: i
    do i=1, this%n
      print '("[ ",i0,"--",i0," ]")', this%intvals(:,i)
    end do
  end subroutine


  function interval_list_count(this) result(cnt)
    class(interval_list_t), intent(in) :: this
    integer(i8) :: cnt

    integer :: i

    cnt = 0_i8
    do i=1, this%n
      cnt = cnt + this%intvals(2,i)-this%intvals(1,i)+1
    end do
  end function


  subroutine instruction_apply(this, acc)
    class(instruction_t), intent(in) :: this
    integer(i8), intent(inout) :: acc

    logical :: condition_met

    select case (this%cond)
    case(COND_NONE)
      condition_met = .true.
    case(COND_GT)
      condition_met = acc > this%cond_arg
    case(COND_LT)
      condition_met = acc < this%cond_arg
    end select

    if (.not. condition_met) return
    select case(this%task)
    case(TASK_ADD)
      acc = acc + this%arg
    case(TASK_DIFF)
      acc = this%arg - acc
    end select
  end subroutine instruction_apply


  function read_instructions(file) result(instructions)
    character(len=*), intent(in) :: file
    type(instruction_t), allocatable :: instructions(:)

    type(string_t), allocatable :: lines(:)
    integer :: i

    lines = read_strings(file)
    allocate(instructions(size(lines)))
    do i=1, size(lines)
      instructions(i) = parse_instruction(lines(i)%str)
    end do
  end function read_instructions


  type(instruction_t) function parse_instruction(str) result(new)
    character(len=*), intent(in) :: str

    type(string_t), allocatable :: tokens(:)
    integer :: ios

    call split(str, ' ', tokens)
    if (size(tokens)/=5 .and. size(tokens)/=9) error stop &
        'unexpected syntax'
    if (tokens(1)%str/='acc' .or. tokens(2)%str/='=') error stop &
        '''acc ='' expected'
    if (tokens(3)%str=='acc') then
      new%task = TASK_ADD
      if (tokens(4)%str/='+') error stop &
          'could not confirm task ADD'
      read(tokens(5)%str,*,iostat=ios) new%arg
    else if (tokens(5)%str=='acc') then
      new%task = TASK_DIFF
      if (tokens(4)%str/='-') error stop &
          'could not confirm task DIFF'
      read(tokens(3)%str,*,iostat=ios) new%arg
    else
      error stop 'could not identify task'
    end if
    if (ios/=0) error stop 'could not read argument of the instruction'

    if (size(tokens)==5) then
      new%cond = COND_NONE
    else
      select case (tokens(8)%str)
      case('<')
        new%cond = COND_LT
      case('>')
        new%cond = COND_GT
      case default
        error stop 'could not identify cond'
      end select
      read(tokens(9)%str,*,iostat=ios) new%cond_arg
      if (ios/=0) error stop &
          'could not read argument of the condition in the instuction'
    end if
  end function parse_instruction
end module day2611_mod