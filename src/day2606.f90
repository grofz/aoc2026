module day2606_mod
  use graph_mod,  only : graph_t, handle_t, MAP_NULL
  use graph_user_mod, only : VSIZE_RPAR, VSIZE_IPAR, ESIZE_RPAR, ESIZE_IPAR
  use parse_mod, only : string_t, read_strings
  use iso_fortran_env, only : DP => real64, I1 => int8
  implicit none

  integer, parameter :: RPAR_VB = 5, RPAR_TARGET=4, IPAR_ROW=1, IPAR_COL=2, &
      IPAR_ID = 3, POS_NOT_KNOWN=-1

contains
  subroutine day2606(file)
    character(len=*), intent(in) :: file

    type(graph_t) :: g
    type(handle_t), allocatable :: vhandles(:)
    integer :: lab_count, ans1
    character(len=10) :: ans2

    ! Import graph and verify it is connected
    call g%initialize(is_directed_graph=.false.)
    call import_graph_from_file(file, g, vhandles)
    call g%connected_components(lab_count=lab_count)
    if (lab_count /= 1) error stop 'graph not connected'

    ! Part 1
    call g%betweenness(position_vb=RPAR_VB)
    ans1 = maxloc(g%vertices(1:g%nvertices)%rpar(RPAR_VB), 1)
    ans1 = g%vertices(ans1)%ipar(IPAR_ID)

    ! Part 2 
    ! STAGE A - triangulate as much as possible from three known points
    block
      integer, parameter :: x(3) = [47, 29, 56], y(3) = [30, 59, 35]
      integer :: ix, iy, d(3), j, sols_found, solx, soly, points_located
      real(dp) :: rl

      call g%shortest_path(position_distance=1, position_cost=1, start_vertex=vhandles(1))
      call g%shortest_path(position_distance=2, position_cost=1, start_vertex=vhandles(2))
      call g%shortest_path(position_distance=3, position_cost=1, start_vertex=vhandles(3))

      points_located = 0
      do j=1, g%nvertices
        sols_found = 0
        if (any(g%vertices(j)%rpar(1:3)==huge(rl))) error stop 'not conencted'
        d = g%vertices(j)%rpar(1:3)
        do ix=1,100
        do iy =1,100

          if (d(1)==abs(ix-x(1))+abs(iy-y(1)) .and. &
              d(2)==abs(ix-x(2))+abs(iy-y(2)) .and. &
              d(3)==abs(ix-x(3))+abs(iy-y(3)) ) then
            solx = ix
            soly = iy
            sols_found = sols_found+1
          endif
        end do
        end do
        if (sols_found==1) then
          g%vertices(j)%ipar(IPAR_ROW) = solx
          g%vertices(j)%ipar(IPAR_COL) = soly
          points_located = points_located + 1
        end if
      end do
      print '("  Identified ",i0," positions in stage A")', points_located
    end block

    ! Stage B
    block
      integer :: ix, iy, j, x, y, sols_found, solx, soly
      logical :: valid_flag
      call g%shortest_path(position_distance=RPAR_TARGET, position_cost=1, start_vertex=vhandles(2026))
      sols_found = 0
      do ix=1,100
      do iy =1,100
        valid_flag = .true.
        do j=1, g%nvertices
          x = g%vertices(j)%ipar(IPAR_ROW)
          y = g%vertices(j)%ipar(IPAR_COL)
          if (x==POS_NOT_KNOWN .or. y==POS_NOT_KNOWN) cycle
          valid_flag = valid_flag .and. &
            g%vertices(j)%rpar(RPAR_TARGET)==abs(ix-x)+abs(iy-y) 
          if (.not. valid_flag) exit
        end do
        if (valid_flag) then
          sols_found = sols_found + 1
          solx = ix
          soly = iy
        end if
      enddo
      enddo
      if (sols_found /=1) error stop 'stage B - only one solution expected'
      write(ans2,'(i0,",",i0)') solx, soly
    end block

    print '("06 Part 1: ",i0,l2)', ans1, ans1==943
    print '("06 Part 2: ",a,l2)', ans2, ans2=='43,58'
  end subroutine day2606


  subroutine import_graph_from_file(file, g, vhandles)
    character(len=*), intent(in) :: file
    type(graph_t), intent(inout) :: g
    type(handle_t), allocatable, intent(out) :: vhandles(:)

    integer :: i, j
    integer, allocatable :: arr(:)
    type(string_t), allocatable :: lines(:)

    block
      integer :: maxid
      lines = read_strings(file)
      maxid = -1
      do i=1, size(lines)
        arr = parse_line_from_file(lines(i)%str)
        maxid = max(maxid, maxval(arr))
      end do
      allocate(vhandles(maxid))
    end block

    block ! now add edges (and vertices where needed)
      type(handle_t) :: edge
      integer :: ipar(ESIZE_IPAR)
      real(DP) :: rpar(ESIZE_RPAR)
      integer :: vipar(VSIZE_IPAR)
      real(DP) :: vrpar(VSIZE_RPAR)
      vipar = 0
      vipar(IPAR_ROW) = POS_NOT_KNOWN
      vipar(IPAR_COL) = POS_NOT_KNOWN
      vrpar = 0.0
      ipar = 0
      rpar = 0.0
      rpar(1) = 1.0

      do i=1, size(lines)
        arr = parse_line_from_file(lines(i)%str)
        if (vhandles(arr(1))%get_handle_type() == 0_I1) then 
          vipar(IPAR_ID) = arr(1)
          vhandles(arr(1)) = g%add_vertex(vipar, vrpar)
        end if
        do j=2, size(arr)
          if (vhandles(arr(j))%get_handle_type() == 0_I1) then 
            vipar(IPAR_ID) = arr(j)
            vhandles(arr(j)) = g%add_vertex(vipar, vrpar)
          end if
          edge = g%add_edge(vhandles(arr(1)),vhandles(arr(j)),ipar,rpar)
        end do
      end do
    end block
    print '("  Graph with ",i0," vertices and ",i0," edges")', g%nvertices, g%nedges
  end subroutine import_graph_from_file


  function parse_line_from_file(str) result(arr)
    character(len=*), intent(in) :: str
    integer, allocatable :: arr(:)

    integer :: tmparr(5) ! only node and its maximum four neighbours
    integer :: delims(0:5), ndelims, ios, p, i
!
! Example of a line to parse
!   237-423,660,1037,211
!
    ndelims = 1   ! count of ',' plus one
    delims(0) = 0 ! left ghost delimiter
    delims(1) = scan(str,'-')
    if (delims(1)==0) error stop 'parse_line_from_file - hyphen not found'
    p = 1
    do i=2, ubound(delims,1)-1
      delims(ndelims+1) = p-1 + scan(str(p:),',')
      if (delims(ndelims+1)==p-1) exit ! no more commas
      ndelims = ndelims + 1
      p = delims(ndelims)+1
    end do
    delims(ndelims+1) = len(str)+1 ! right ghost delimiter
    do i=1, ndelims+1
      read(str(delims(i-1)+1:delims(i)-1),*,iostat=ios) tmparr(i)
      if (ios/=0) error stop 'parse_line_from_file - could not read integer'
    end do
    allocate(arr(ndelims+1))
    arr = tmparr(1:ndelims+1)
  end function parse_line_from_file
end module day2606_mod