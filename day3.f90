program day3
  implicit none
  integer :: info,gridwidth,yval,numsq1,numsq2,countsquares,countsquaresrot
  character(len=200) :: line
  logical,dimension(:,:),allocatable :: grid

  write(*,*)"Advent of Code 2026 day 3, parts 1 and 2"

! Note - input is assumed to be square grid, smaller than 200x200 in size. 
! Open file and find the record length = gridwidth. 
! Use this to allocate storage for the grid.

  open(10,file="day3in.txt")
  read(10,'(a)',iostat=info) line
  gridwidth=len(trim(line))
  allocate (grid(gridwidth,gridwidth))

! We now have the first line (y) of the grid, process it so that # = true
! and anything else (assumed .) = false.

  yval=1
  call processline(line,grid,yval,gridwidth)

! Populate the rest of the grid using the remainder of the file

  do
    read(10,'(a)',iostat=info) line
    if (info<0) exit
    yval=yval+1
    call processline(line,grid,yval,gridwidth)
  end do
  close(10)

! Count the number of small squares contained in the grid

! Non-rotated
  numsq1=countsquares(grid,gridwidth)

! Non-rotated + rotated
  numsq2=countsquaresrot(grid,gridwidth)

  write(*,*)""
  write(*,*)"Part 1: The number of squares in the grid is ",numsq1
  write(*,*)"Part 2: The number of squares, including rotations, is ",numsq2

end program day3

subroutine processline(line,grid,y,width)
  implicit none
  integer,intent(in) :: y,width
  character(len=width),intent(in) :: line
  logical,intent(inout) :: grid(width,width)
  integer :: x 

  do x=1,width
    grid(x,y)=(line(x:x)=='#' ? .true.:.false.)
  end do

end subroutine processline

integer function countsquares(grid,width)
  implicit none
  integer,intent(in) :: width
  logical,intent(in) :: grid(width,width)
  integer :: x,y,x1,y1

  countsquares=0

! There's no point attempting to count squares from the last row or column
! of the grid, so use width-1 as the bounds for the do loops

  do y=1,width-1
    do x=1,width-1
      ! Only need to consider grid co-ordinates with a # in them
      if (grid(x,y)) then
        ! Evaluate all of the potential squares with this # as the top left
        ! corner of a square. Add 1 to the count if all 4 vertices are #.
        x1=x+1
        y1=y+1
        do
          ! Don't look beyond the edge of the grid
          if (x1>width.or.y1>width) exit
          countsquares=countsquares+(((grid(x1,y).eqv..true.).and. &
                                      (grid(x,y1).eqv..true.).and. &
                                      (grid(x1,y1).eqv..true.)) ? 1:0)
          ! Next potential vertice
          x1=x1+1
          y1=y1+1
        end do
      end if
    end do
  end do

end function countsquares

integer function countsquaresrot(grid,width)
  implicit none
  integer,intent(in) :: width
  logical,intent(in) :: grid(width,width)
  complex :: v,v1,v2,v3
  integer :: x,y,x1,y1,x2,y2,x3,y3,xstep,ystep

  countsquaresrot=0

  do y=1,width
    do x=1,width
      ! Only need to consider grid co-ordinates with a # in them
      if (grid(x,y)) then
        ! Evaluate all of the potential squares with this # as the first
        ! corner of a square. Add 1 to the count if all 4 vertices are #.
        v=complex(x,y)
        do ystep=0,width-y
          do xstep=0,width-x
            ! Ignore if xstep & ystep are 0 (a point is not a square)
            if ((xstep==0).and.(ystep==0)) exit
            ! Don't look beyond the edges of the grid - can go negative when
            ! looking for rotated squares
            v1=v+complex(xstep,ystep)
            x1=real(v1)
            y1=aimag(v1)
            if (x1>width.or.y1>width.or.x1<1.or.y1<1) exit
            v2=v1+complex(-ystep,xstep)
            x2=real(v2)
            y2=aimag(v2)
            if (x2>width.or.y2>width.or.x2<1.or.y2<1) exit
            v3=v2+complex(-xstep,-ystep)
            x3=real(v3)
            y3=aimag(v3)
            if (x3>width.or.y3>width.or.x3<1.or.y3<1) exit

            ! If we are here, We have 3 more points inside the grid,
            ! but are they the 3 missing corners of a square?

            countsquaresrot=countsquaresrot+(((grid(x1,y1).eqv..true.).and. &
                                              (grid(x2,y2).eqv..true.).and. &
                                              (grid(x3,y3).eqv..true.)) ? 1:0)
          end do
        end do
      end if
    end do
  end do

end function countsquaresrot
