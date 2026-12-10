module gridmod
  character,allocatable :: grid(:,:)

end module gridmod

program day10p1
  use iso_fortran_env
  use gridmod
  implicit none
  integer :: info,num,xylen,numbots,numshel,l1,vc,steps,rc
  integer(int64) :: regions(10),total  
  complex :: bcoords(30),scoords(30),visited(10000)
  logical :: found
  character(len=200) :: line

  write(*,*)"Advent of Code 2026 day 10, part 1"

! Read the starting grid(s) from the file line by line. Both the sample grids
! and puzzle input fit onto one large square grid. Work this size out first.
  open(10,file="day10in.txt")

! Read the last line of the file to get the grid square size required
  do
    read(10,'(a)',iostat=info) line
    if (info<0) exit
  end do
  xylen=len_trim(line)
  allocate(grid(xylen,xylen))

! Rewind the file and read it again to populate the grid
  rewind(10)
  num=0
  do
    read(10,'(a)',iostat=info) line
    if (info<0) exit
    num=num+1
    call populate(line,xylen,num)
  end do
  close(10)
  !call printgrid(xylen)

! Find the robot ('@') co-ordnates. Note that the sample
! and puzzle input is arranged so that the first robot goes to the first
! shelter and so on

  call finditem('@',xylen,bcoords,numbots)

! Keep a track of the regions - the robot starts from the same y point
! in each region; if it changes we have a new region. Set region array to
! contain the value 1 - that way we can simply use product(regions) to 
! calculate the result.
  rc=1
  regions=1
! Walk each robot to shelter
  do l1=1,numbots
    found=.false.
    vc=0
    visited=(0,0)
    steps=0
    call walk(bcoords(l1),visited,vc,found,steps)
!   Include the result into the correct region as a sum (from 0!)
    if (l1==1) then 
      regions(rc)=steps
    else
      if (int(aimag(bcoords(l1)))/=int(aimag(bcoords(l1-1)))) then 
        rc=rc+1
        regions(rc)=0 
      end if
      regions(rc)=regions(rc)+steps
    end if
  end do
  total=product(regions)
  write(*,*)""
  write(*,*)"Part 1: Product of regional instruction steps is ",total

end program day10p1

recursive subroutine walk(start,visited,vc,found,steps)
  ! Implements a BFS
  use gridmod
  implicit none
  complex,intent(inout) :: start
  complex,intent(inout) :: visited(10000)
  integer,intent(inout) :: vc,steps
  logical,intent(inout) :: found

!            move      up    right down  left
  complex :: move(4)=[(0,-1),(1,0),(0,1),(-1,0)]
  complex :: pnext
  integer :: l1,l2
  logical :: seen

! This is the recursion exit condition
  if (found) return

! Mark starting point as visited
  vc=vc+1
  visited(vc)=start

! Check all four directions to see if we can move
  do l1=1,4
!   Abandon this loop if the shelter has been found earlier in the same loop
    if (found) exit
    pnext=start+move(l1)
    if (grid(int(real(pnext)),int(aimag(pnext))) == '.') then
      seen=.false.
      do l2=vc,1,-1
        if (visited(l2)==pnext) then
          seen=.true.
          exit
        end if
      end do
      if (.not.seen) then
        steps=steps+1
        call walk(pnext,visited,vc,found,steps)
        if (.not.found) steps=steps-1
      end if
    else if (grid(int(real(pnext)),int(aimag(pnext))) == 'S') then
      ! We're done - return and unwind the recursion
      steps=steps+1
      found=.true.
      return
    end if
  end do

end subroutine walk

subroutine finditem(item,xyval,coords,num)
  use gridmod
  implicit none
  character,intent(in) :: item
  integer,intent(in) :: xyval
  complex,intent(out) :: coords(30)
  integer,intent(out) :: num

  integer :: idx,idy

  num=0
  do idy=1,xyval
    do idx=1,xyval
      if (grid(idx,idy)==item) then
        num=num+1
        coords(num)=complex(idx,idy)
      end if
    end do
  end do

end subroutine finditem

subroutine populate(row,rowlen,yval)
  use gridmod
  implicit none
  integer,intent(in) :: rowlen,yval
  character(len=rowlen),intent(in) :: row
  integer :: x

! Populates the grid with the characters read from the file
  do x=1,rowlen
    grid(x,yval)=row(x:x)
  end do

end subroutine populate
