module gridmod
  integer,allocatable :: grid(:,:)
  integer,allocatable :: newgrid(:,:)
  integer :: xoff(4)=[0,1,0,-1]
  integer :: yoff(4)=[-1,0,1,0]
! Order of the offsets from the point is important.
! They are ordered above,right,below,left.

end module gridmod

program day9p1
  use iso_fortran_env
  use gridmod
  implicit none
  integer :: info,num,xylen,idx,idy
  integer(int64) :: printtime
  logical :: changes,changed,tryfill
  character(len=200) :: line

  write(*,*)"Advent of Code 2026 day 9, part 1"

! Read the starting grid from the file line by line
  open(10,file="day9in.txt")
  num=0
  do
    read(10,'(a)',iostat=info) line
    if (info<0) exit
    num=num+1
    if (num==1) then
      xylen=len_trim(line)
      ! The grid is square, and padded
      allocate(grid(0:xylen+1,0:xylen+1))
      ! Assume everything is an obstruction (-1) for now ...
      do idy=0,xylen+1
        do idx=0,xylen+1
          grid(idx,idy)=-1
        end do
      end do
    end if
    call populate(line,xylen,num)
  end do
  close(10)

! Part 1
! Go through the grid multiple times, looking at each . (0)
! If it has 3 or 4 .s next to it, is not constrained so cannot
! be determined. If there are two or fewer there are at least 2 neighbouring
! points that are F,J,7,L,- or |. If two of these are either inward facing or
! outward facing then we have a fully constrained point whose type can be
! determined. Keep traversing the grid until a complete pass results in no
! changes. The cost (in microseconds) of the pcb print can then be calculated.

  do
    ! call printgrid(xylen)
    changes=.false.
    newgrid=grid
    do idy=1,xylen
      do idx=1,xylen
        if (grid(idx,idy)==0) then
          changed=tryfill(idx,idy)
          if (changed) changes=.true.
        end if
      end do
    end do
    grid=newgrid
    if (.not.changes) exit
  end do

  !call printgrid(xylen)
  write(*,*)""
  write(*,*)"Part 1: Time to print is ",printtime(xylen)," microseconds"

end program day9p1

logical function tryfill(x,y)
  use gridmod
  implicit none
  integer,intent(in) :: x,y

  integer :: numneigh,l1,neigh(4),blocks(4),connects(4)

  ! Count the number of neighbours that are not . (0)
  numneigh=0
  do l1=1,4
    numneigh=numneigh+(grid(x+xoff(l1),y+yoff(l1))==0 ? 0:1)
    neigh(l1)=grid(x+xoff(l1),y+yoff(l1))
  end do

  select case (numneigh)
    case(0,1)
      ! Point is not constrained, so can't fill it
      tryfill=.false.
    case(2,3,4)
      tryfill=.true.
      ! Work through the points to find neighbours that can't connect
      ! Neighbours are always in the order top, right, bottom, left
      blocks=0
      connects=0
      ! If neighbour above is J,L,- or # it's blocked, else it connects
      if ((neigh(1)==13).or.            &  ! J(13)
          (neigh(1)==11).or.            &  ! L(11)
          (neigh(1)==3).or.             &  ! -(3)
          (neigh(1)==-1)) then             ! #(-1)
        blocks(1)=1
      else 
        if (neigh(1)>0) connects(1)=1
      end if
      ! If right neighbour is F,L,| or # it's blocked, else it connects
      if ((neigh(2)==5).or.             &  ! F(5)
          (neigh(2)==11).or.            &  ! L(11)
          (neigh(2)==2).or.             &  ! |(2)
          (neigh(2)==-1)) then             ! #(-1)
        blocks(2)=2
      else 
        if (neigh(2)>0) connects(2)=2
      end if
      ! If neighbour below is F,7,- or # it's blocked, else it connects
      if ((neigh(3)==5).or.             &  ! F(5)
          (neigh(3)==7).or.             &  ! 7(7)
          (neigh(3)==3).or.             &  ! -(3)
          (neigh(3)==-1)) then             ! #(-1)
        blocks(3)=4
      else 
        if (neigh(3)>0) connects(3)=4
      end if
      ! If left neighbour is J,7,| or # it can't connect
      if ((neigh(4)==13).or.            &  ! J(13)
          (neigh(4)==7).or.             &  ! 7(7)
          (neigh(4)==2).or.             &  ! |(2)
          (neigh(4)==-1)) then             ! #(-1)
        blocks(4)=8
      else
        if (neigh(4)>0) connects(4)=8
      end if
      ! If sum(blocks) is 0,1,2,4 or 8 and sum(connects) is 0,1,2,4 or 8
      ! we don't have enough info to place a piece here. Values below do
      ! work (assumes each point can only have a maximum of 2 blocks or 2
      ! connects).
      ! (L=3, |=5, F=6, J=9, -=10 and 7=12)
      select case (sum(blocks))
        case (3)
          newgrid(x,y)=7
        case (5)
          newgrid(x,y)=3
        case (6)
          newgrid(x,y)=13
        case (9)
          newgrid(x,y)=5
        case (10)
          newgrid(x,y)=2
        case (12)
          newgrid(x,y)=11
        case default
          tryfill=.false.
      end select 
      ! Only run this select if tryfill is false, reset tryfill to true
      if (.not.tryfill) then
        tryfill=.true.
        select case (sum(connects))
          case (3)
            newgrid(x,y)=11
          case (5)
            newgrid(x,y)=2
          case (6)
            newgrid(x,y)=5
          case (9)
            newgrid(x,y)=13
          case (10)
            newgrid(x,y)=3
          case (12)
            newgrid(x,y)=7
          case default
            tryfill=.false.
         end select 
       end if
  end select

end function tryfill

integer(int64) function printtime(xyval)
  use gridmod
  use iso_fortran_env
  implicit none
  integer,intent(in) :: xyval
  integer :: idx,idy

  printtime=0
  do idy=1,xyval
    do idx=1,xyval
      !Ignore obstructions (-1s) and damaged traces (0s)
      if (grid(idx,idy)>0) & 
        printtime=printtime+(grid(idx,idy)*(1+(idx-1)*1000+(idy-1)))
    end do
  end do

end function printtime
  
subroutine printgrid(xyval)
  use gridmod
  implicit none
  integer,intent(in) :: xyval
  integer :: idx,idy

  do idy=0,xyval+1
    do idx=0,xyval+1
      write(*,'(200i3)',advance='no')grid(idx,idy)
    end do
    write(*,*)""
  end do
  write(*,*)""

end subroutine printgrid

subroutine populate(row,rowlen,yval)
  use gridmod
  implicit none
  integer,intent(in) :: rowlen,yval
  character(len=rowlen),intent(in) :: row

  integer :: x,cost

! Populates the grid with costs. -1 used to indicate an obsruction
  do x=1,rowlen
    select case (row(x:x))
      case('#') 
        cost=-1
      case('.') 
        cost=0
      case('|') 
        cost=2
      case('-') 
        cost=3
      case('F') 
        cost=5
      case('7') 
        cost=7
      case('L') 
        cost=11
      case('J') 
        cost=13
      case default
        write(*,*)"Unknown grid element ",row(x:x)
        stop 8
    end select
  grid(x,yval)=cost
  end do

end subroutine populate
