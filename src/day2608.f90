module day2608_mod
  use iso_fortran_env, only : I8 => int64
  use parse_mod, only : string_t, read_strings, split
  implicit none

contains
  subroutine day2608(file)
    character(len=*), intent(in) :: file

    character(len=:), allocatable :: seed
    integer(I8) :: pass_start, pass_len

    integer(i8) :: i, j, c

    call read_from_input(file, seed, pass_start, pass_len)
    print '("Problem: ",a," with ",i0," and ",i0)', seed, pass_start, pass_len

   !do j=0, pass_len-1
    do j=pass_start, pass_start+pass_len-1
      i = j
      do c = 1,10
        if (i<=2*len(seed)) exit
        i = parent_pos(i, len(seed))
      end do
      print *, j, '->',i
    end do


  end subroutine day2608


  function parent_pos(n, seed_len) result(prev_n)
    integer(I8), intent(in) :: n
    integer, intent(in) :: seed_len
    integer(I8) :: prev_n

    integer(I8) :: igen, ioffset, tmp(2)

    tmp = sum2n(n-seed_len)
    igen = tmp(1)
    ioffset = tmp(2)
    prev_n = seed_len+igen+ioffset
  end function


  pure function sum2n(as)
    integer(I8), intent(in) :: as
    integer(I8) :: sum2n(2) ! (1)=n, (2)=how far from n

    integer(I8) :: i, aslast, asnow

    aslast = 0
    i = 1
    do
      asnow = as_sum(i)
      if (asnow >= as) exit
      aslast = asnow
      i = i+1
    end do
    sum2n(1) = i
    sum2n(2) = as - aslast
    sum2n(2) = sum2n(1) - sum2n(2) ! reverse
  end function


  pure integer(I8) function as_sum(n)
    integer(I8), intent(in) :: n
!
! Sum of 1, 2, 3, ..., N
!
    as_sum = (n + 1_I8) * (n/2_I8)
    if (mod(n,2_I8)/=0_I8) as_sum = as_sum + (n+1_I8)/2_I8
  end function as_sum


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
