module day2608_mod
  use iso_fortran_env, only : I8 => int64, DP => real64
  use parse_mod, only : string_t, read_strings, split
  implicit none
  integer(I8), parameter :: OFFSET=100000000000000_I8
contains
  subroutine day2608(file)
    character(len=*), intent(in) :: file

    character(len=:), allocatable :: seed, ans1, ans2
    integer(I8) :: pass_start, pass_len

    call read_from_input(file, seed, pass_start, pass_len)
!   print '("Problem: ",a," with ",i0," and ",i0)', seed, pass_start, pass_len
    allocate(character(len=pass_len) :: ans1, ans2)

    call solve_part(seed, pass_start, ans1)
    print '("08 Part 1: ",a,l2)', ans1, ans1=='jgbgqwfjgqnkfwbg'

    call solve_part(seed, pass_start+OFFSET, ans2)
    print '("08 Part 2: ",a,l2)', ans2, ans2=='kfjqgbwnkffwqgbw'
  end subroutine day2608


  pure subroutine solve_part(seed, pass_start, ans)
    character(len=*), intent(in) :: seed
    integer(I8), intent(in) :: pass_start
    character(len=*), intent(out) :: ans

    integer(I8) :: i, j

    do j=pass_start, pass_start+len(ans)-1
      i = j
      do
        if (i<=len(seed)) exit
        i = parent_pos(i, len(seed))
      end do
      ans(j-pass_start+1:j-pass_start+1) = seed(i:i)
    end do
  end subroutine solve_part


  pure function parent_pos(pos, seed_len) result(prev_pos)
    integer(I8), intent(in) :: pos
    integer, intent(in) :: seed_len
    integer(I8) :: prev_pos

    integer(I8) :: irow, icol

    ! Remove "seed_len" to see how many characters were added to the seed
    call trianglepos(pos-seed_len, irow, icol)
    ! Our character was added in step "irow"
    ! This includes characters at positions between  "irow" and "irow+irow-1" 
    prev_pos = 2*irow-1
    ! Characters were copied in reverse
    prev_pos = prev_pos - icol + 1
  end function parent_pos


  pure subroutine trianglepos(n, irow, icol)
    integer(I8), intent(in) :: n 
    integer(I8), intent(out) :: irow, icol
!
! Trianlge: 1
!           2  3
!           4  5  6
!           7  8  9  10
! Given a number, return its position in the triangle
!
    integer(I8) :: aslast, asnow
    integer, parameter :: MODE_INTEGER=1, MODE_FAST=2
    integer, parameter :: MODE=MODE_FAST

    select case(MODE)
    case(MODE_INTEGER) ! purely integer O(sqrt(N))
      aslast = 0
      irow = 1
      do
        asnow = sum_integers_to_n(irow)
        if (asnow >= n) exit
        aslast = asnow
        irow = irow+1
      end do
      icol = n - aslast
    case(MODE_FAST) ! O(1)
      irow = int( sqrt(2.0_DP*real(n, DP)), I8)
      ! adjust down if overshoot
      do while (sum_integers_to_n(irow - 1_I8) >= n)
        irow = irow - 1_I8
      end do
      ! adjust up if undershoot
      do while (sum_integers_to_n(irow) < n)
        irow = irow + 1_I8
      end do
      icol = n - sum_integers_to_n(irow - 1_I8)
    end select
  end subroutine trianglepos


  pure integer(I8) function sum_integers_to_n(n) result(res)
    integer(I8), intent(in) :: n
!
! Sum of 1, 2, 3, ..., N
!
    res = (n + 1_I8) * (n/2_I8)
    if (mod(n,2_I8)/=0_I8) res = res + (n+1_I8)/2_I8
  end function sum_integers_to_n


  subroutine read_from_input(file, seed, pass_start, pass_len)
    character(len=*), intent(in) :: file
    character(len=:), allocatable, intent(out) :: seed
    integer(I8), intent(out) :: pass_start, pass_len

    type(string_t), allocatable :: lines(:), words(:)
    integer :: ios

    lines = read_strings(file)
    if (size(lines)/=3) error stop 'Three lines of input expected'
    call split(lines(1)%str, ' ', words)
    if (size(words)<2) error stop 'Two words on the first line expected'
    if (words(1)%str /= "Seed:") error stop 'Invalid first line'
    allocate(character(len=len(words(2)%str)) :: seed)
    seed = words(2)%str

    call split(lines(2)%str, ' ', words)
    if (size(words)<3) error stop 'Three words on the second line expected'
    read(words(3)%str, *, iostat=ios) pass_start
    if (ios/=0 .or. words(2)%str/="start:") error stop 'Could not determine pass_start'

    call split(lines(3)%str, ' ', words)
    if (size(words)<3) error stop 'Three words on the third line expected'
    read(words(3)%str, *, iostat=ios) pass_len
    if (ios/=0 .or. words(2)%str/="length:") error stop 'Could not determine pass_len'
  end subroutine
end module day2608_mod
